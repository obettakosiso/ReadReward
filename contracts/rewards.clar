;; ReadReward - Decentralized Book Club & Reading Incentive System

(define-trait reading-certificate-trait
  (
    (transfer (uint principal principal) (response bool uint))
    (get-owner (uint) (response (optional principal) uint))
    (get-last-token-id () (response uint uint))
    (get-token-uri (uint) (response (optional (string-utf8 256)) uint))
  )
)

(define-constant ERR-NOT-MODERATOR (err u700))
(define-constant ERR-PAYMENT-LOW (err u701))
(define-constant ERR-RESTRICTED (err u702))
(define-constant ERR-SCHOLAR-CLAIMED (err u703))
(define-constant ERR-WRONG-READER (err u704))
(define-constant ERR-LIBRARY-CLOSED (err u705))
(define-constant ERR-PROCESS-ERROR (err u706))
(define-constant ERR-PAGES-INSUFFICIENT (err u707))
(define-constant ERR-CERT-PROBLEM (err u708))
(define-constant ERR-READER-UNKNOWN (err u709))
(define-constant ERR-EMPTY-ENTRY (err u710))

(define-constant library-moderator tx-sender)
(define-constant certificate-metadata "https://readreward.books/certificate")
(define-constant scholar-pages-needed u50)
(define-constant knowledge-multiplier u14)
(define-constant reading-session-blocks u288)

(define-data-var entry-fee uint u600000)
(define-data-var library-treasury uint u0)
(define-data-var total-readers uint u0)
(define-data-var library-open bool true)
(define-data-var reading-log-id uint u0)

(define-map reader-library 
    principal 
    {
        books-purchased: uint,
        total-books-read: uint,
        last-reading-block: uint,
        scholar-badge-earned: bool,
        reading-streak: uint
    }
)

(define-map book-completion-log 
    uint 
    {
        reader: principal,
        purchase-price: uint,
        finished-at: uint,
        certificate-num: uint,
        book-genre: (optional (string-ascii 64))
    }
)

(define-fungible-token knowledge-points)

(define-private (check-moderator)
    (is-eq tx-sender library-moderator)
)

(define-private (load-reader-data (bookworm principal))
    (default-to 
        {
            books-purchased: u0,
            total-books-read: u0,
            last-reading-block: u0,
            scholar-badge-earned: false,
            reading-streak: u0
        }
        (map-get? reader-library bookworm)
    )
)

(define-private (record-reading (bookworm principal) (price uint))
    (let (
        (profile (load-reader-data bookworm))
        (books-done (+ (get total-books-read profile) u1))
        (spent (+ (get books-purchased profile) price))
        (current-streak (get reading-streak profile))
        (prev-read (get last-reading-block profile))
        (updated-streak (if (< (- block-height prev-read) reading-session-blocks)
            (+ current-streak u1)
            u1))
    )
    (map-set reader-library 
        bookworm
        {
            books-purchased: spent,
            total-books-read: books-done,
            last-reading-block: block-height,
            scholar-badge-earned: (get scholar-badge-earned profile),
            reading-streak: updated-streak
        }
    ))
)

(define-public (finish-book (price uint) (genre (optional (string-ascii 64))))
    (begin
        (asserts! (var-get library-open) ERR-LIBRARY-CLOSED)
        (asserts! (> price u0) ERR-EMPTY-ENTRY)
        (asserts! (>= price (var-get entry-fee)) ERR-PAYMENT-LOW)
        
        (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
        
        (var-set library-treasury (+ (var-get library-treasury) price))
        (record-reading tx-sender price)
        
        (try! (ft-mint? knowledge-points price tx-sender))
        
        (map-set book-completion-log 
            (var-get reading-log-id)
            {
                reader: tx-sender,
                purchase-price: price,
                finished-at: block-height,
                certificate-num: (var-get reading-log-id),
                book-genre: genre
            }
        )
        
        (var-set reading-log-id (+ (var-get reading-log-id) u1))
        
        (if (is-eq (get total-books-read (load-reader-data tx-sender)) u1)
            (var-set total-readers (+ (var-get total-readers) u1))
            true
        )
        
        (ok true)
    )
)

(define-public (update-entry-fee (new-fee uint))
    (begin
        (asserts! (check-moderator) ERR-NOT-MODERATOR)
        (asserts! (> new-fee u0) ERR-EMPTY-ENTRY)
        (var-set entry-fee new-fee)
        (ok true)
    )
)

(define-public (toggle-library)
    (begin
        (asserts! (check-moderator) ERR-NOT-MODERATOR)
        (var-set library-open (not (var-get library-open)))
        (ok true)
    )
)

(define-public (withdraw-treasury (amount uint))
    (begin
        (asserts! (check-moderator) ERR-NOT-MODERATOR)
        (asserts! (> amount u0) ERR-EMPTY-ENTRY)
        (try! (as-contract (stx-transfer? amount tx-sender library-moderator)))
        (ok true)
    )
)

(define-read-only (get-reader-profile (bookworm principal))
    (match (map-get? reader-library bookworm)
        data (ok data)
        ERR-READER-UNKNOWN
    )
)

(define-read-only (get-book-record (id uint))
    (match (map-get? book-completion-log id)
        record (ok record)
        ERR-READER-UNKNOWN
    )
)

(define-read-only (library-statistics)
    (ok {
        total-treasury: (var-get library-treasury),
        reader-base: (var-get total-readers),
        base-fee: (var-get entry-fee),
        library-status: (var-get library-open),
        books-logged: (var-get reading-log-id)
    })
)