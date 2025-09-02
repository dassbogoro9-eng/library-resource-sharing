;; Library Resource Sharing Contract
;; Inter-library lending system with book availability tracking,
;; reservation management, and automated return processing

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-BOOK-NOT-FOUND (err u101))
(define-constant ERR-BOOK-NOT-AVAILABLE (err u102))
(define-constant ERR-INVALID-RESERVATION (err u103))
(define-constant ERR-BOOK-ALREADY-RETURNED (err u104))
(define-constant ERR-LIBRARY-NOT-FOUND (err u105))
(define-constant ERR-OVERDUE-FINE-PENDING (err u106))

;; Maximum lending period in blocks (30 days)
(define-constant MAX-LENDING-PERIOD u4320)

;; Data Variables
(define-data-var next-book-id uint u1)
(define-data-var next-library-id uint u1)
(define-data-var next-reservation-id uint u1)

;; Data Maps
;; Libraries registry
(define-map libraries
  uint
  {
    name: (string-ascii 50),
    address: (string-ascii 100),
    admin: principal,
    active: bool
  }
)

;; Book catalog
(define-map books
  uint
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    isbn: (string-ascii 20),
    library-id: uint,
    available: bool,
    total-copies: uint,
    available-copies: uint
  }
)

;; Lending records
(define-map lending-records
  uint
  {
    borrower: principal,
    library-id: uint,
    book-id: uint,
    borrowed-at: uint,
    due-date: uint,
    returned-at: (optional uint),
    overdue-fine: uint
  }
)

;; Reservations
(define-map reservations
  uint
  {
    reserver: principal,
    book-id: uint,
    library-id: uint,
    reserved-at: uint,
    expires-at: uint,
    fulfilled: bool
  }
)

;; User lending history
(define-map user-lending-history
  principal
  { total-borrowed: uint, active-loans: uint, overdue-fines: uint }
)

;; Library admin mapping
(define-map library-admins principal uint)

;; Public Functions

;; Register a new library
(define-public (register-library (name (string-ascii 50)) (address (string-ascii 100)))
  (let
    ((library-id (var-get next-library-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set libraries library-id
      {
        name: name,
        address: address,
        admin: tx-sender,
        active: true
      }
    )
    (map-set library-admins tx-sender library-id)
    (var-set next-library-id (+ library-id u1))
    (ok library-id)
  )
)

;; Add a book to library catalog
(define-public (add-book (title (string-ascii 100)) (author (string-ascii 50)) (isbn (string-ascii 20)) (library-id uint) (copies uint))
  (let
    ((book-id (var-get next-book-id))
     (library (unwrap! (map-get? libraries library-id) ERR-LIBRARY-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get admin library))) ERR-NOT-AUTHORIZED)
    (map-set books book-id
      {
        title: title,
        author: author,
        isbn: isbn,
        library-id: library-id,
        available: true,
        total-copies: copies,
        available-copies: copies
      }
    )
    (var-set next-book-id (+ book-id u1))
    (ok book-id)
  )
)

;; Borrow a book
(define-public (borrow-book (book-id uint) (library-id uint))
  (let
    ((book (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
     (library (unwrap! (map-get? libraries library-id) ERR-LIBRARY-NOT-FOUND))
     (reservation-id (var-get next-reservation-id))
     (current-block stacks-block-height)
     (due-date (+ current-block MAX-LENDING-PERIOD))
     (user-history (default-to { total-borrowed: u0, active-loans: u0, overdue-fines: u0 }
                                (map-get? user-lending-history tx-sender))))
    (asserts! (get active library) ERR-LIBRARY-NOT-FOUND)
    (asserts! (and (get available book) (> (get available-copies book) u0)) ERR-BOOK-NOT-AVAILABLE)
    (asserts! (is-eq u0 (get overdue-fines user-history)) ERR-OVERDUE-FINE-PENDING)
    
    ;; Update book availability
    (map-set books book-id
      (merge book { available-copies: (- (get available-copies book) u1),
                   available: (> (- (get available-copies book) u1) u0) }))
    
    ;; Create lending record
    (map-set lending-records reservation-id
      {
        borrower: tx-sender,
        library-id: library-id,
        book-id: book-id,
        borrowed-at: current-block,
        due-date: due-date,
        returned-at: none,
        overdue-fine: u0
      }
    )
    
    ;; Update user history
    (map-set user-lending-history tx-sender
      (merge user-history
        { total-borrowed: (+ (get total-borrowed user-history) u1),
          active-loans: (+ (get active-loans user-history) u1) }))
    
    (var-set next-reservation-id (+ reservation-id u1))
    (ok reservation-id)
  )
)

;; Return a book
(define-public (return-book (lending-id uint))
  (let
    ((lending-record (unwrap! (map-get? lending-records lending-id) ERR-INVALID-RESERVATION))
     (book (unwrap! (map-get? books (get book-id lending-record)) ERR-BOOK-NOT-FOUND))
     (current-block stacks-block-height)
     (is-overdue (> current-block (get due-date lending-record)))
     (fine (if is-overdue (* (- current-block (get due-date lending-record)) u1) u0))
     (user-history (unwrap! (map-get? user-lending-history tx-sender)
                           (err u999))))
    (asserts! (is-eq tx-sender (get borrower lending-record)) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (get returned-at lending-record)) ERR-BOOK-ALREADY-RETURNED)
    
    ;; Update lending record
    (map-set lending-records lending-id
      (merge lending-record
        { returned-at: (some current-block),
          overdue-fine: fine }))
    
    ;; Update book availability
    (map-set books (get book-id lending-record)
      (merge book
        { available-copies: (+ (get available-copies book) u1),
          available: true }))
    
    ;; Update user history
    (map-set user-lending-history tx-sender
      (merge user-history
        { active-loans: (- (get active-loans user-history) u1),
          overdue-fines: (+ (get overdue-fines user-history) fine) }))
    
    (ok { returned: true, fine: fine })
  )
)

;; Reserve a book
(define-public (reserve-book (book-id uint) (library-id uint))
  (let
    ((book (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
     (library (unwrap! (map-get? libraries library-id) ERR-LIBRARY-NOT-FOUND))
     (reservation-id (var-get next-reservation-id))
     (current-block stacks-block-height)
     (expires-at (+ current-block u1440))) ;; 7 days expiry
    (asserts! (get active library) ERR-LIBRARY-NOT-FOUND)
    (asserts! (is-eq u0 (get available-copies book)) ERR-BOOK-NOT-AVAILABLE)
    
    (map-set reservations reservation-id
      {
        reserver: tx-sender,
        book-id: book-id,
        library-id: library-id,
        reserved-at: current-block,
        expires-at: expires-at,
        fulfilled: false
      }
    )
    
    (var-set next-reservation-id (+ reservation-id u1))
    (ok reservation-id)
  )
)

;; Pay overdue fine
(define-public (pay-fine (amount uint))
  (let
    ((user-history (unwrap! (map-get? user-lending-history tx-sender)
                           (err u999))))
    (asserts! (>= amount (get overdue-fines user-history)) ERR-NOT-AUTHORIZED)
    
    (map-set user-lending-history tx-sender
      (merge user-history { overdue-fines: u0 }))
    
    ;; In a real implementation, this would handle STX payment
    (ok true)
  )
)

;; Read-only Functions

;; Get book details
(define-read-only (get-book (book-id uint))
  (map-get? books book-id)
)

;; Get library details
(define-read-only (get-library (library-id uint))
  (map-get? libraries library-id)
)

;; Get lending record
(define-read-only (get-lending-record (lending-id uint))
  (map-get? lending-records lending-id)
)

;; Get reservation details
(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations reservation-id)
)

;; Get user lending history
(define-read-only (get-user-history (user principal))
  (map-get? user-lending-history user)
)

;; Check if book is available
(define-read-only (is-book-available (book-id uint))
  (match (map-get? books book-id)
    book (ok (and (get available book) (> (get available-copies book) u0)))
    (err ERR-BOOK-NOT-FOUND)
  )
)

;; Get books by library
(define-read-only (get-library-books (library-id uint))
  ;; This is a simplified version - in practice, you'd need a more complex query system
  (ok library-id)
)

;; Get overdue loans (simplified - would need iteration in full implementation)
(define-read-only (check-overdue-status (lending-id uint))
  (match (map-get? lending-records lending-id)
    lending-record
      (if (is-none (get returned-at lending-record))
        (ok (> stacks-block-height (get due-date lending-record)))
        (ok false))
    (err ERR-INVALID-RESERVATION)
  )
)
