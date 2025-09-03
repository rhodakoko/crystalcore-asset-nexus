;; CrystalCore Asset Nexus: Distributed Creative Asset Management Framework
;; 
;; Digital asset registry enabling decentralized creative content management
;; Supports content registration, ownership transfers, and collection curation
;; Implemented in Clarity for transparent and secure creative asset operations

;; ------------------------------------------------------------
;; System Error Definitions
;; ------------------------------------------------------------
(define-constant ERR-CONTENT-MISSING (err u301))
(define-constant ERR-CONTENT-DUPLICATE (err u302))  
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-DURATION-BOUNDS (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-PRIVILEGE-DENIED (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-FORBIDDEN-ACTION (err u308))
(define-constant NEXUS-ADMIN tx-sender)

;; ------------------------------------------------------------
;; Global State Trackers
;; ------------------------------------------------------------
(define-data-var total-content-entries uint u0)
(define-data-var total-group-entries uint u0)

;; ------------------------------------------------------------
;; Core Data Structures
;; ------------------------------------------------------------

;; Primary content asset registry
(define-map content-asset-vault
    {entry-id: uint}
    {
        title: (string-ascii 64),
        creator: (string-ascii 32), 
        owner: principal,
        duration: uint,
        registration-height: uint,
        genre: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Content access control system
(define-map asset-permissions
    {content-ref: uint, user-ref: principal}
    {permitted: bool}
)

;; User collection management
(define-map user-collection-data
    {owner: principal, collection-ref: uint}
    {
        name: (string-ascii 64),
        info: (string-ascii 128),
        created-at: uint,
        updated-at: uint,
        item-count: uint,
        public-view: bool
    }
)

;; Collection content mapping
(define-map collection-items
    {owner: principal, collection-ref: uint, content-ref: uint}
    {
        added-at: uint,
        position: uint
    }
)

;; User collection counters
(define-map owner-collection-stats
    {owner: principal}
    {current-collection-id: uint}
)

;; Content group registry
(define-map content-groups
    {group-ref: uint}
    {
        group-name: (string-ascii 64),
        details: (string-ascii 256),
        administrator: principal,
        theme: (string-ascii 32),
        established-at: uint,
        last-modified: uint,
        member-count: uint,
        open-collaboration: bool
    }
)

;; Group membership tracking
(define-map group-participants
    {group-ref: uint, participant: principal}
    {
        active-member: bool,
        joined-at: uint,
        is-administrator: bool
    }
)

;; Group content associations
(define-map group-content-links
    {group-ref: uint, content-ref: uint}
    {
        added-by: principal,
        linked-at: uint
    }
)

;; Access grant tracking
(define-map access-records
    {content-ref: uint, grantor: principal, grantee: principal}
    {
        granted-at: uint,
        revoked-at: uint,
        currently-active: bool
    }
)

;; User feedback system
(define-map content-reviews
    {content-ref: uint, reviewer: principal}
    {
        rating: uint,
        review-text: (optional (string-ascii 256)),
        reviewed-at: uint,
        first-review-at: uint
    }
)

;; Feedback aggregation
(define-map review-summaries
    {content-ref: uint}
    {
        total-reviews: uint,
        last-review-at: uint
    }
)

;; ------------------------------------------------------------
;; Internal Helper Functions
;; ------------------------------------------------------------

;; Check if content exists in vault
(define-private (content-in-vault (content-ref uint))
    (is-some (map-get? content-asset-vault {entry-id: content-ref}))
)

;; Verify ownership of content
(define-private (verify-content-owner (content-ref uint) (claimant principal))
    (match (map-get? content-asset-vault {entry-id: content-ref})
        asset-info (is-eq (get owner asset-info) claimant)
        false
    )
)

;; Extract content duration
(define-private (extract-content-duration (content-ref uint))
    (default-to u0 
        (get duration 
            (map-get? content-asset-vault {entry-id: content-ref})
        )
    )
)

;; Validate single metadata tag
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Validate metadata tag list
(define-private (validate-metadata-list (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Get user's current collection counter
(define-private (fetch-collection-counter (owner principal))
    (get current-collection-id (default-to {current-collection-id: u0} 
        (map-get? owner-collection-stats {owner: owner})))
)

;; Format content for bulk operations
(define-private (format-content-ref (content-ref uint))
    {content-ref: content-ref}
)

;; Add content to group during batch operations
(define-private (link-content-to-group (content-info {content-ref: uint}))
    (let
        ((content-ref (get content-ref content-info)))
        (and 
            (content-in-vault content-ref)
            (map-insert group-content-links
                {group-ref: (var-get total-group-entries), content-ref: content-ref}
                {
                    added-by: tx-sender,
                    linked-at: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions
;; ------------------------------------------------------------

;; Register new creative content
(define-public (vault-new-content 
        (title (string-ascii 64))
        (creator (string-ascii 32))
        (duration uint)
        (genre (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-content-id (+ (var-get total-content-entries) u1)))

        ;; Input validation checks
        (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len creator) u0) (< (len creator) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> duration u0) (< duration u10000)) ERR-DURATION-BOUNDS)
        (asserts! (and (> (len genre) u0) (< (len genre) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-list metadata-tags) ERR-INVALID-IDENTIFIER)

        ;; Store content in vault
        (map-insert content-asset-vault
            {entry-id: next-content-id}
            {
                title: title,
                creator: creator,
                owner: tx-sender,
                duration: duration,
                registration-height: block-height,
                genre: genre,
                metadata-tags: metadata-tags
            }
        )

        ;; Set initial permissions
        (map-insert asset-permissions
            {content-ref: next-content-id, user-ref: tx-sender}
            {permitted: true}
        )

        ;; Update global counter
        (var-set total-content-entries next-content-id)
        (ok next-content-id)
    )
)

;; Remove content from vault
(define-public (vault-remove-content (content-ref uint))
    (let
        ((asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING)))

        ;; Authorization checks
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (is-eq (get owner asset-info) tx-sender) ERR-ACCESS-DENIED)

        ;; Clean up data
        (map-delete content-asset-vault {entry-id: content-ref})
        (map-delete asset-permissions {content-ref: content-ref, user-ref: tx-sender})
        (ok true)
    )
)

;; Transfer content ownership
(define-public (transfer-content-ownership (content-ref uint) (new-owner principal))
    (let
        ((asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING)))

        ;; Authorization validation
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (is-eq (get owner asset-info) tx-sender) ERR-ACCESS-DENIED)

        ;; Execute ownership transfer
        (map-set content-asset-vault
            {entry-id: content-ref}
            (merge asset-info {owner: new-owner})
        )
        (ok true)
    )
)

;; Modify existing content properties
(define-public (modify-content-properties 
        (content-ref uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING)))

        ;; Authorization and validation
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (is-eq (get owner asset-info) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-DURATION-BOUNDS)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-list updated-tags) ERR-INVALID-IDENTIFIER)

        ;; Apply updates
        (map-set content-asset-vault
            {entry-id: content-ref}
            (merge asset-info {
                title: updated-title,
                duration: updated-duration,
                genre: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Add content to user collection
(define-public (include-in-collection 
        (collection-ref uint)
        (content-ref uint)
    )
    (let
        ((collection-info (unwrap! (map-get? user-collection-data {owner: tx-sender, collection-ref: collection-ref}) ERR-CONTENT-MISSING))
         (asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING))
         (user-permissions (default-to {permitted: false} (map-get? asset-permissions {content-ref: content-ref, user-ref: tx-sender}))))

        ;; Validation checks
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (or 
                    (is-eq (get owner asset-info) tx-sender)
                    (get permitted user-permissions)
                  ) 
                ERR-PRIVILEGE-DENIED)

        ;; Prevent duplicates
        (asserts! (is-none (map-get? collection-items {owner: tx-sender, collection-ref: collection-ref, content-ref: content-ref})) 
                 ERR-CONTENT-DUPLICATE)

        (ok true)
    )
)

;; Grant user access to content
(define-public (authorize-content-access 
        (content-ref uint)
        (target-user principal)
    )
    (let
        ((asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING)))

        ;; Authorization validation
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (is-eq (get owner asset-info) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (not (is-eq tx-sender target-user)) ERR-INVALID-IDENTIFIER)

        ;; Check for existing permissions
        (asserts! (is-none (map-get? asset-permissions {content-ref: content-ref, user-ref: target-user})) 
                 ERR-CONTENT-DUPLICATE)

        ;; Create permission entry
        (map-insert asset-permissions
            {content-ref: content-ref, user-ref: target-user}
            {permitted: true}
        )

        ;; Log access grant
        (map-insert access-records
            {content-ref: content-ref, grantor: tx-sender, grantee: target-user}
            {
                granted-at: block-height,
                revoked-at: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Revoke user access to content
(define-public (revoke-content-access 
        (content-ref uint)
        (target-user principal)
    )
    (let
        ((asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING))
         (access-info (unwrap! (map-get? access-records {content-ref: content-ref, grantor: tx-sender, grantee: target-user}) ERR-CONTENT-MISSING)))

        ;; Authorization validation
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (is-eq (get owner asset-info) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (get currently-active access-info) ERR-PRIVILEGE-DENIED)

        (ok true)
    )
)

;; Submit content evaluation
(define-public (evaluate-content 
        (content-ref uint)
        (rating uint)
        (review-text (optional (string-ascii 256)))
    )
    (let
        ((asset-info (unwrap! (map-get? content-asset-vault {entry-id: content-ref}) ERR-CONTENT-MISSING))
         (user-permissions (default-to {permitted: false} (map-get? asset-permissions {content-ref: content-ref, user-ref: tx-sender})))
         (prior-review (map-get? content-reviews {content-ref: content-ref, reviewer: tx-sender})))

        ;; Access and input validation
        (asserts! (content-in-vault content-ref) ERR-CONTENT-MISSING)
        (asserts! (or 
                    (is-eq (get owner asset-info) tx-sender)
                    (get permitted user-permissions)
                  ) 
                ERR-PRIVILEGE-DENIED)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-IDENTIFIER)

        ;; Validate review text if provided
        (if (is-some review-text)
            (asserts! (and 
                        (> (len (default-to "" review-text)) u0) 
                        (< (len (default-to "" review-text)) u257)
                      ) 
                    ERR-INVALID-IDENTIFIER)
            true
        )

        ;; Process review submission
        (if (is-some prior-review)
            ;; Update existing review
            (map-set content-reviews
                {content-ref: content-ref, reviewer: tx-sender}
                {
                    rating: rating,
                    review-text: review-text,
                    reviewed-at: block-height,
                    first-review-at: (get first-review-at (unwrap! prior-review ERR-CONTENT-MISSING))
                }
            )
            ;; Create new review
            (map-insert content-reviews
                {content-ref: content-ref, reviewer: tx-sender}
                {
                    rating: rating,
                    review-text: review-text,
                    reviewed-at: block-height,
                    first-review-at: block-height
                }
            )
        )

        ;; Update review statistics
        (match (map-get? review-summaries {content-ref: content-ref})
            existing-summary (map-set review-summaries
                {content-ref: content-ref}
                (merge existing-summary {
                    total-reviews: (if (is-some prior-review) 
                                  (get total-reviews existing-summary) 
                                  (+ (get total-reviews existing-summary) u1)),
                    last-review-at: block-height
                })
            )
            (map-insert review-summaries
                {content-ref: content-ref}
                {
                    total-reviews: u1,
                    last-review-at: block-height
                }
            )
        )

        (ok true)
    )
)


