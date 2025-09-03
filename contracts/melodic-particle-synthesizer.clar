;; Melodic Particle Synthesizer
;;
;; Enables decentralized management of audio compositions through blockchain technology
;; Supports ownership tracking, access control, and community curation mechanisms
;; Implements secure transfer protocols and collaborative workspace management

(define-constant SYSTEM_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED_ACCESS (err u305))
(define-constant ERR_INVALID_DURATION (err u304))
(define-constant ERR_ACCESS_DENIED (err u306))
(define-constant ERR_ADMIN_PRIVILEGES_REQUIRED (err u307))
(define-constant ERR_FORBIDDEN_OPERATION (err u308))
(define-constant ERR_RESOURCE_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_RESOURCE (err u302))
(define-constant ERR_INVALID_IDENTIFIER (err u303))

;; Global tracking variables for system state
(define-data-var total-audio-assets uint u0)
(define-data-var total-workspace-groups uint u0)

;; Primary asset metadata storage
(define-map audio-asset-metadata
    {asset-key: uint}
    {
        track-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        current-owner: principal,
        duration-in-seconds: uint,
        creation-block: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control matrix for asset permissions
(define-map listener-permissions
    {asset-reference: uint, user-address: principal}
    {permission-status: bool}
)

;; User collection management system
(define-map user-collection-metadata
    {collection-owner: principal, collection-index: uint}
    {
        collection-name: (string-ascii 64),
        collection-description: (string-ascii 128),
        timestamp-created: uint,
        timestamp-modified: uint,
        total-tracks: uint,
        public-visibility: bool
    }
)

;; Collection content tracking
(define-map collection-track-entries
    {owner: principal, collection-ref: uint, track-ref: uint}
    {
        timestamp-added: uint,
        ordering-position: uint
    }
)

;; User collection counters
(define-map user-collection-counters
    {user: principal}
    {most-recent-collection: uint}
)

;; Workspace group definitions
(define-map collaborative-workspace-registry
    {workspace-identifier: uint}
    {
        workspace-name: (string-ascii 64),
        workspace-details: (string-ascii 256),
        workspace-creator: principal,
        musical-genre: (string-ascii 32),
        timestamp-established: uint,
        timestamp-updated: uint,
        track-count: uint,
        collaboration-enabled: bool
    }
)

;; Workspace membership tracking
(define-map workspace-membership
    {workspace-ref: uint, member-address: principal}
    {
        active-member: bool,
        join-timestamp: uint,
        is-workspace-founder: bool
    }
)

;; Workspace track associations
(define-map workspace-track-links
    {workspace-ref: uint, track-ref: uint}
    {
        added-by: principal,
        timestamp-linked: uint
    }
)

;; Permission grant history tracking
(define-map access-grant-ledger
    {track-id: uint, granter: principal, grantee: principal}
    {
        granted-at-block: uint,
        revoked-at-block: uint,
        currently-active: bool
    }
)

;; User evaluation system
(define-map track-evaluations
    {track-reference: uint, reviewer: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        last-updated: uint,
        first-review-timestamp: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-aggregates
    {track-reference: uint}
    {
        total-reviews: uint,
        most-recent-review: uint
    }
)

;; Validation helper for track existence verification
(define-private (verify-track-exists (track-id uint))
    (is-some (map-get? audio-asset-metadata {asset-key: track-id}))
)

;; Authorization check for track ownership
(define-private (verify-track-ownership (track-id uint) (user-principal principal))
    (match (map-get? audio-asset-metadata {asset-key: track-id})
        track-info (is-eq (get current-owner track-info) user-principal)
        false
    )
)

;; Duration retrieval utility
(define-private (fetch-track-duration (track-id uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? audio-asset-metadata {asset-key: track-id})
        )
    )
)

;; Tag validation for metadata consistency
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Batch tag validation utility
(define-private (validate-metadata-tag-list (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Collection ID retrieval helper
(define-private (fetch-user-latest-collection (user-principal principal))
    (get most-recent-collection (default-to {most-recent-collection: u0} 
        (map-get? user-collection-counters {user: user-principal})))
)

;; Track ID preparation for batch operations
(define-private (format-track-reference (track-id uint))
    {track-reference: track-id}
)

;; Workspace track integration utility
(define-private (link-track-to-workspace (track-data {track-reference: uint}))
    (let
        ((track-ref (get track-reference track-data)))
        (and 
            (verify-track-exists track-ref)
            (map-insert workspace-track-links
                {workspace-ref: (var-get total-workspace-groups), track-ref: track-ref}
                {
                    added-by: tx-sender,
                    timestamp-linked: block-height
                }
            )
        )
    )
)

;; Primary track registration function
(define-public (register-audio-track
        (track-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (duration-seconds uint)
        (genre (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-id (+ (var-get total-audio-assets) u1)))

        ;; Input parameter validation
        (asserts! (and (> (len track-title) u0) (< (len track-title) u65)) ERR_INVALID_IDENTIFIER)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) ERR_INVALID_IDENTIFIER)
        (asserts! (and (> duration-seconds u0) (< duration-seconds u10000)) ERR_INVALID_DURATION)
        (asserts! (and (> (len genre) u0) (< (len genre) u33)) ERR_INVALID_IDENTIFIER)
        (asserts! (validate-metadata-tag-list metadata-tags) ERR_INVALID_IDENTIFIER)

        ;; Register new audio asset
        (map-insert audio-asset-metadata
            {asset-key: next-asset-id}
            {
                track-title: track-title,
                artist-name: artist-name,
                current-owner: tx-sender,
                duration-in-seconds: duration-seconds,
                creation-block: block-height,
                genre-classification: genre,
                metadata-tags: metadata-tags
            }
        )

        ;; Grant initial access to creator
        (map-insert listener-permissions
            {asset-reference: next-asset-id, user-address: tx-sender}
            {permission-status: true}
        )

        ;; Update global counter
        (var-set total-audio-assets next-asset-id)
        (ok next-asset-id)
    )
)

;; Asset removal from registry
(define-public (remove-audio-track (track-id uint))
    (let
        ((track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-id}) ERR_RESOURCE_NOT_FOUND)))

        ;; Ownership verification
        (asserts! (verify-track-exists track-id) ERR_RESOURCE_NOT_FOUND)
        (asserts! (is-eq (get current-owner track-info) tx-sender) ERR_UNAUTHORIZED_ACCESS)

        ;; Remove asset data
        (map-delete audio-asset-metadata {asset-key: track-id})
        (map-delete listener-permissions {asset-reference: track-id, user-address: tx-sender})
        (ok true)
    )
)

;; Ownership transfer mechanism
(define-public (transfer-track-ownership (track-id uint) (recipient-address principal))
    (let
        ((track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-id}) ERR_RESOURCE_NOT_FOUND)))

        ;; Authorization checks
        (asserts! (verify-track-exists track-id) ERR_RESOURCE_NOT_FOUND)
        (asserts! (is-eq (get current-owner track-info) tx-sender) ERR_UNAUTHORIZED_ACCESS)

        ;; Execute ownership transfer
        (map-set audio-asset-metadata
            {asset-key: track-id}
            (merge track-info {current-owner: recipient-address})
        )
        (ok true)
    )
)

;; Track metadata modification system
(define-public (modify-track-metadata
        (track-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-id}) ERR_RESOURCE_NOT_FOUND)))

        ;; Permission and input validation
        (asserts! (verify-track-exists track-id) ERR_RESOURCE_NOT_FOUND)
        (asserts! (is-eq (get current-owner track-info) tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR_INVALID_IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR_INVALID_DURATION)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) ERR_INVALID_IDENTIFIER)
        (asserts! (validate-metadata-tag-list updated-tags) ERR_INVALID_IDENTIFIER)

        ;; Apply metadata updates
        (map-set audio-asset-metadata
            {asset-key: track-id}
            (merge track-info {
                track-title: updated-title,
                duration-in-seconds: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Personal collection integration function
(define-public (integrate-track-into-collection
        (collection-ref uint)
        (track-reference uint)
    )
    (let
        ((collection-info (unwrap! (map-get? user-collection-metadata {collection-owner: tx-sender, collection-index: collection-ref}) ERR_RESOURCE_NOT_FOUND))
         (track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-reference}) ERR_RESOURCE_NOT_FOUND))
         (user-access (default-to {permission-status: false} (map-get? listener-permissions {asset-reference: track-reference, user-address: tx-sender}))))

        ;; Access and existence validation
        (asserts! (verify-track-exists track-reference) ERR_RESOURCE_NOT_FOUND)
        (asserts! (or 
                    (is-eq (get current-owner track-info) tx-sender)
                    (get permission-status user-access)
                  ) 
                ERR_ACCESS_DENIED)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? collection-track-entries {owner: tx-sender, collection-ref: collection-ref, track-ref: track-reference})) 
                 ERR_DUPLICATE_RESOURCE)

        (ok true)
    )
)

;; Access permission granting system
(define-public (authorize-track-access
        (track-reference uint)
        (target-user principal)
    )
    (let
        ((track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-reference}) ERR_RESOURCE_NOT_FOUND)))

        ;; Permission verification
        (asserts! (verify-track-exists track-reference) ERR_RESOURCE_NOT_FOUND)
        (asserts! (is-eq (get current-owner track-info) tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (asserts! (not (is-eq tx-sender target-user)) ERR_INVALID_IDENTIFIER)

        ;; Check for existing permissions
        (asserts! (is-none (map-get? listener-permissions {asset-reference: track-reference, user-address: target-user})) 
                 ERR_DUPLICATE_RESOURCE)

        ;; Grant access permissions
        (map-insert listener-permissions
            {asset-reference: track-reference, user-address: target-user}
            {permission-status: true}
        )

        ;; Log permission grant in history
        (map-insert access-grant-ledger
            {track-id: track-reference, granter: tx-sender, grantee: target-user}
            {
                granted-at-block: block-height,
                revoked-at-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Permission revocation mechanism
(define-public (revoke-track-access
        (track-reference uint)
        (target-user principal)
    )
    (let
        ((track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-reference}) ERR_RESOURCE_NOT_FOUND))
         (grant-record (unwrap! (map-get? access-grant-ledger {track-id: track-reference, granter: tx-sender, grantee: target-user}) ERR_RESOURCE_NOT_FOUND)))

        ;; Authorization and status validation
        (asserts! (verify-track-exists track-reference) ERR_RESOURCE_NOT_FOUND)
        (asserts! (is-eq (get current-owner track-info) tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (asserts! (get currently-active grant-record) ERR_ACCESS_DENIED)

        (ok true)
    )
)

;; User feedback submission system
(define-public (record-track-evaluation
        (track-reference uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((track-info (unwrap! (map-get? audio-asset-metadata {asset-key: track-reference}) ERR_RESOURCE_NOT_FOUND))
         (user-access (default-to {permission-status: false} (map-get? listener-permissions {asset-reference: track-reference, user-address: tx-sender})))
         (previous-evaluation (map-get? track-evaluations {track-reference: track-reference, reviewer: tx-sender})))

        ;; Access and input validation
        (asserts! (verify-track-exists track-reference) ERR_RESOURCE_NOT_FOUND)
        (asserts! (or 
                    (is-eq (get current-owner track-info) tx-sender)
                    (get permission-status user-access)
                  ) 
                ERR_ACCESS_DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR_INVALID_IDENTIFIER)

        ;; Commentary length validation when provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    ERR_INVALID_IDENTIFIER)
            true
        )

        ;; Update or create evaluation record
        (if (is-some previous-evaluation)
            ;; Modify existing evaluation
            (map-set track-evaluations
                {track-reference: track-reference, reviewer: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-updated: block-height,
                    first-review-timestamp: (get first-review-timestamp (unwrap! previous-evaluation ERR_RESOURCE_NOT_FOUND))
                }
            )
            ;; Create new evaluation entry
            (map-insert track-evaluations
                {track-reference: track-reference, reviewer: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-updated: block-height,
                    first-review-timestamp: block-height
                }
            )
        )

        ;; Update aggregated statistics
        (match (map-get? evaluation-aggregates {track-reference: track-reference})
            current-stats (map-set evaluation-aggregates
                {track-reference: track-reference}
                (merge current-stats {
                    total-reviews: (if (is-some previous-evaluation) 
                                   (get total-reviews current-stats) 
                                   (+ (get total-reviews current-stats) u1)),
                    most-recent-review: block-height
                })
            )
            (map-insert evaluation-aggregates
                {track-reference: track-reference}
                {
                    total-reviews: u1,
                    most-recent-review: block-height
                }
            )
        )

        (ok true)
    )
)

;; Collaborative workspace creation system
(define-public (create-collaborative-workspace
        (workspace-title (string-ascii 64))
        (workspace-description (string-ascii 256))
        (genre-style (string-ascii 32))
        (seed-tracks (list 20 uint))
        (enable-collaboration bool)
    )
    (let
        ((next-workspace-id (+ (var-get total-workspace-groups) u1))
         (verified-tracks (filter verify-track-exists seed-tracks)))

        ;; Input validation checks
        (asserts! (and (> (len workspace-title) u0) (< (len workspace-title) u65)) ERR_INVALID_IDENTIFIER)
        (asserts! (and (> (len workspace-description) u0) (< (len workspace-description) u257)) ERR_INVALID_IDENTIFIER)
        (asserts! (and (> (len genre-style) u0) (< (len genre-style) u33)) ERR_INVALID_IDENTIFIER)

        ;; Establish creator membership
        (map-insert workspace-membership
            {workspace-ref: next-workspace-id, member-address: tx-sender}
            {
                active-member: true,
                join-timestamp: block-height,
                is-workspace-founder: true
            }
        )

        ;; Link verified tracks to workspace
        (map link-track-to-workspace (map format-track-reference verified-tracks))

        ;; Update workspace counter
        (var-set total-workspace-groups next-workspace-id)

        (ok next-workspace-id)
    )
)

