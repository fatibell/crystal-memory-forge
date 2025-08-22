;; Crystal-Memory-Forge

;; ------------------------------------------------------------
;; System State Management Variables
;; ------------------------------------------------------------
(define-data-var compendium-sequence-tracker uint u0)
(define-data-var manuscript-registry-counter uint u0)

;; ------------------------------------------------------------
;; Protocol Constants and System Error Codes
;; ------------------------------------------------------------
(define-constant PROTOCOL-ARCHITECT tx-sender)
(define-constant ERR-MANUSCRIPT-LOOKUP-FAILED (err u301))
(define-constant ERR-DUPLICATE-MANUSCRIPT-ENTRY (err u302))
(define-constant ERR-INVALID-PARAMETERS (err u303))
(define-constant ERR-BOUNDARY-LIMITS-VIOLATED (err u304))
(define-constant ERR-AUTHENTICATION-FAILURE (err u305))
(define-constant ERR-UNAUTHORIZED-OPERATION (err u306))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u307))
(define-constant ERR-OPERATION-FORBIDDEN (err u308))

;; ------------------------------------------------------------
;; Manuscript Evaluation and Rating Infrastructure
;; ------------------------------------------------------------

;; Individual manuscript evaluation records
(define-map manuscript-evaluations
    {manuscript-ref: uint, evaluator: principal}
    {
        score-value: uint,
        commentary: (optional (string-ascii 256)),
        evaluation-timestamp: uint,
        initial-evaluation-block: uint
    }
)

;; Aggregated evaluation statistics per manuscript
(define-map evaluation-statistics
    {manuscript-ref: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation: uint
    }
)

;; ------------------------------------------------------------
;; Access Control and Permission Management
;; ------------------------------------------------------------

;; Manuscript access authorization registry
(define-map access-authorization-registry
    {content-id: uint, authorized-entity: principal}
    {authorization-status: bool}
)

;; Historical record of permission grants and revocations
(define-map permission-audit-trail
    {content-id: uint, permission-grantor: principal, permission-recipient: principal}
    {
        grant-block-height: uint,
        revocation-block-height: uint,
        current-validity: bool
    }
)

;; ------------------------------------------------------------
;; Core Manuscript Registry Infrastructure
;; ------------------------------------------------------------

;; Primary manuscript metadata storage
(define-map manuscript-metadata-registry
    {manuscript-id: uint}
    {
        work-title: (string-ascii 64),
        original-author: (string-ascii 32),
        rights-holder: principal,
        temporal-length: uint,
        registration-block: uint,
        content-category: (string-ascii 32),
        descriptive-labels: (list 8 (string-ascii 24))
    }
)

;; ------------------------------------------------------------
;; Curatorial Collection Management System
;; ------------------------------------------------------------

;; Compendium registry for curated collections
(define-map curatorial-compendium-registry
    {compendium-id: uint}
    {
        compendium-title: (string-ascii 64),
        curatorial-summary: (string-ascii 256),
        collection-architect: principal,
        thematic-focus: (string-ascii 32),
        establishment-block: uint,
        modification-timestamp: uint,
        included-manuscript-count: uint,
        accepts-external-contributions: bool
    }
)

;; Compendium contributor management
(define-map compendium-contributor-registry
    {compendium-ref: uint, contributor-identity: principal}
    {
        participation-status: bool,
        enrollment-block: uint,
        curator-designation: bool
    }
)

;; Manuscripts included in specific compendiums
(define-map compendium-manuscript-associations
    {compendium-ref: uint, manuscript-ref: uint}
    {
        inclusion-contributor: principal,
        inclusion-block-height: uint
    }
)

;; ------------------------------------------------------------
;; Personal Collection Framework
;; ------------------------------------------------------------

;; Individual user collection management
(define-map individual-collection-registry
    {collection-owner: principal, collection-index: uint}
    {
        collection-name: (string-ascii 64),
        collection-summary: (string-ascii 128),
        establishment-timestamp: uint,
        modification-timestamp: uint,
        manuscript-count: uint,
        public-access: bool
    }
)

;; Collection content mapping
(define-map collection-content-mapping
    {owner-identity: principal, collection-index: uint, manuscript-ref: uint}
    {
        inclusion-timestamp: uint,
        sequence-position: uint
    }
)

;; Collection counter tracking per user
(define-map user-collection-trackers
    {user-identity: principal}
    {next-available-collection-id: uint}
)

;; ------------------------------------------------------------
;; Internal Validation and Utility Functions
;; ------------------------------------------------------------

;; Validates existence of manuscript in registry
(define-private (verify-manuscript-existence (manuscript-ref uint))
    (is-some (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}))
)

;; Extracts temporal length of specific manuscript
(define-private (extract-manuscript-duration (manuscript-ref uint))
    (default-to u0 
        (get temporal-length 
            (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref})
        )
    )
)

;; Validates individual descriptive label format
(define-private (validate-descriptive-label (label (string-ascii 24)))
    (and 
        (> (len label) u0)
        (< (len label) u25)
    )
)

;; Validates complete set of descriptive labels
(define-private (validate-label-collection (labels (list 8 (string-ascii 24))))
    (and
        (> (len labels) u0)
        (<= (len labels) u8)
        (is-eq (len (filter validate-descriptive-label labels)) (len labels))
    )
)

;; Confirms rights holder authority for manuscript
(define-private (confirm-rights-authority (manuscript-ref uint) (claimed-holder principal))
    (match (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref})
        manuscript-record (is-eq (get rights-holder manuscript-record) claimed-holder)
        false
    )
)

;; Retrieves next available collection identifier for user
(define-private (fetch-next-collection-identifier (user-identity principal))
    (get next-available-collection-id (default-to {next-available-collection-id: u0} 
        (map-get? user-collection-trackers {user-identity: user-identity})))
)

;; ------------------------------------------------------------
;; Public Interface Functions - Manuscript Management
;; ------------------------------------------------------------

;; Creates new manuscript entry in the registry
(define-public (establish-manuscript-record 
        (work-title (string-ascii 64))
        (original-author (string-ascii 32))
        (temporal-length uint)
        (content-category (string-ascii 32))
        (descriptive-labels (list 8 (string-ascii 24)))
    )
    (let
        ((new-manuscript-identifier (+ (var-get manuscript-registry-counter) u1)))

        ;; Parameter validation procedures
        (asserts! (and (> (len work-title) u0) (< (len work-title) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len original-author) u0) (< (len original-author) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> temporal-length u0) (< temporal-length u10000)) ERR-BOUNDARY-LIMITS-VIOLATED)
        (asserts! (and (> (len content-category) u0) (< (len content-category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-label-collection descriptive-labels) ERR-INVALID-PARAMETERS)

        ;; Establish manuscript metadata record
        (map-insert manuscript-metadata-registry
            {manuscript-id: new-manuscript-identifier}
            {
                work-title: work-title,
                original-author: original-author,
                rights-holder: tx-sender,
                temporal-length: temporal-length,
                registration-block: block-height,
                content-category: content-category,
                descriptive-labels: descriptive-labels
            }
        )

        ;; Initialize access authorization for creator
        (map-insert access-authorization-registry
            {content-id: new-manuscript-identifier, authorized-entity: tx-sender}
            {authorization-status: true}
        )

        ;; Update registry counter and return new identifier
        (var-set manuscript-registry-counter new-manuscript-identifier)
        (ok new-manuscript-identifier)
    )
)

;; Removes manuscript from registry system
(define-public (dissolve-manuscript-record (manuscript-ref uint))
    (let
        ((manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED)))

        ;; Authorization validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (is-eq (get rights-holder manuscript-record) tx-sender) ERR-AUTHENTICATION-FAILURE)

        ;; Remove manuscript records from system
        (map-delete manuscript-metadata-registry {manuscript-id: manuscript-ref})
        (map-delete access-authorization-registry {content-id: manuscript-ref, authorized-entity: tx-sender})
        (ok true)
    )
)

;; Transfers manuscript ownership to new rights holder
(define-public (reassign-manuscript-ownership (manuscript-ref uint) (new-rights-holder principal))
    (let
        ((manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED)))

        ;; Authorization validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (is-eq (get rights-holder manuscript-record) tx-sender) ERR-AUTHENTICATION-FAILURE)

        ;; Execute ownership transfer
        (map-set manuscript-metadata-registry
            {manuscript-id: manuscript-ref}
            (merge manuscript-record {rights-holder: new-rights-holder})
        )
        (ok true)
    )
)

;; Modifies manuscript metadata attributes
(define-public (modify-manuscript-attributes 
        (manuscript-ref uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-labels (list 8 (string-ascii 24)))
    )
    (let
        ((manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED)))

        ;; Authorization and parameter validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (is-eq (get rights-holder manuscript-record) tx-sender) ERR-AUTHENTICATION-FAILURE)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-BOUNDARY-LIMITS-VIOLATED)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-label-collection updated-labels) ERR-INVALID-PARAMETERS)

        ;; Execute metadata modification
        (map-set manuscript-metadata-registry
            {manuscript-id: manuscript-ref}
            (merge manuscript-record {
                work-title: updated-title,
                temporal-length: updated-duration,
                content-category: updated-category,
                descriptive-labels: updated-labels
            })
        )
        (ok true)
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions - Access Control
;; ------------------------------------------------------------

;; Establishes access authorization for manuscript
(define-public (establish-manuscript-authorization 
        (manuscript-ref uint)
        (recipient-entity principal)
    )
    (let
        ((manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED)))

        ;; Authorization validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (is-eq (get rights-holder manuscript-record) tx-sender) ERR-AUTHENTICATION-FAILURE)
        (asserts! (not (is-eq tx-sender recipient-entity)) ERR-INVALID-PARAMETERS)

        ;; Prevent duplicate authorization
        (asserts! (is-none (map-get? access-authorization-registry {content-id: manuscript-ref, authorized-entity: recipient-entity})) 
                 ERR-DUPLICATE-MANUSCRIPT-ENTRY)

        ;; Create authorization record
        (map-insert access-authorization-registry
            {content-id: manuscript-ref, authorized-entity: recipient-entity}
            {authorization-status: true}
        )

        ;; Document in audit trail
        (map-insert permission-audit-trail
            {content-id: manuscript-ref, permission-grantor: tx-sender, permission-recipient: recipient-entity}
            {
                grant-block-height: block-height,
                revocation-block-height: u0,
                current-validity: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted manuscript authorization
(define-public (revoke-manuscript-authorization 
        (manuscript-ref uint)
        (recipient-entity principal)
    )
    (let
        ((manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED))
         (audit-record (unwrap! (map-get? permission-audit-trail {content-id: manuscript-ref, permission-grantor: tx-sender, permission-recipient: recipient-entity}) ERR-MANUSCRIPT-LOOKUP-FAILED)))

        ;; Authorization validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (is-eq (get rights-holder manuscript-record) tx-sender) ERR-AUTHENTICATION-FAILURE)
        (asserts! (get current-validity audit-record) ERR-UNAUTHORIZED-OPERATION)

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions - Evaluation System
;; ------------------------------------------------------------

;; Records evaluation for specific manuscript
(define-public (record-manuscript-evaluation 
        (manuscript-ref uint)
        (score-value uint)
        (commentary (optional (string-ascii 256)))
    )
    (let
        ((manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization-registry {content-id: manuscript-ref, authorized-entity: tx-sender})))
         (existing-evaluation (map-get? manuscript-evaluations {manuscript-ref: manuscript-ref, evaluator: tx-sender})))

        ;; Authorization validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (or 
                    (is-eq (get rights-holder manuscript-record) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                ERR-UNAUTHORIZED-OPERATION)
        (asserts! (and (>= score-value u1) (<= score-value u5)) ERR-INVALID-PARAMETERS)

        ;; Validate commentary length when provided
        (if (is-some commentary)
            (asserts! (and 
                        (> (len (default-to "" commentary)) u0) 
                        (< (len (default-to "" commentary)) u257)
                      ) 
                    ERR-INVALID-PARAMETERS)
            true
        )

        ;; Process evaluation record
        (if (is-some existing-evaluation)
            ;; Modify existing evaluation
            (map-set manuscript-evaluations
                {manuscript-ref: manuscript-ref, evaluator: tx-sender}
                {
                    score-value: score-value,
                    commentary: commentary,
                    evaluation-timestamp: block-height,
                    initial-evaluation-block: (get initial-evaluation-block (unwrap! existing-evaluation ERR-MANUSCRIPT-LOOKUP-FAILED))
                }
            )
            ;; Establish new evaluation
            (map-insert manuscript-evaluations
                {manuscript-ref: manuscript-ref, evaluator: tx-sender}
                {
                    score-value: score-value,
                    commentary: commentary,
                    evaluation-timestamp: block-height,
                    initial-evaluation-block: block-height
                }
            )
        )

        ;; Update statistical aggregation
        (match (map-get? evaluation-statistics {manuscript-ref: manuscript-ref})
            current-statistics (map-set evaluation-statistics
                {manuscript-ref: manuscript-ref}
                (merge current-statistics {
                    total-evaluations: (if (is-some existing-evaluation) 
                                      (get total-evaluations current-statistics) 
                                      (+ (get total-evaluations current-statistics) u1)),
                    most-recent-evaluation: block-height
                })
            )
            (map-insert evaluation-statistics
                {manuscript-ref: manuscript-ref}
                {
                    total-evaluations: u1,
                    most-recent-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions - Collection Management
;; ------------------------------------------------------------

;; Incorporates manuscript into personal collection
(define-public (incorporate-into-personal-collection 
        (collection-index uint)
        (manuscript-ref uint)
    )
    (let
        ((collection-record (unwrap! (map-get? individual-collection-registry {collection-owner: tx-sender, collection-index: collection-index}) ERR-MANUSCRIPT-LOOKUP-FAILED))
         (manuscript-record (unwrap! (map-get? manuscript-metadata-registry {manuscript-id: manuscript-ref}) ERR-MANUSCRIPT-LOOKUP-FAILED))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization-registry {content-id: manuscript-ref, authorized-entity: tx-sender}))))

        ;; Authorization validation
        (asserts! (verify-manuscript-existence manuscript-ref) ERR-MANUSCRIPT-LOOKUP-FAILED)
        (asserts! (or 
                    (is-eq (get rights-holder manuscript-record) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                ERR-UNAUTHORIZED-OPERATION)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? collection-content-mapping {owner-identity: tx-sender, collection-index: collection-index, manuscript-ref: manuscript-ref})) 
                 ERR-DUPLICATE-MANUSCRIPT-ENTRY)

        (ok true)
    )
)

