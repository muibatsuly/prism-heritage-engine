;; Prism Heritage Engine: Advanced Creative Asset Management Protocol
;; Decentralized registry system for digital creative works and licensing infrastructure

;; ============================================================================
;; ERROR CODE DEFINITIONS AND SYSTEM CONSTANTS
;; ============================================================================

(define-constant PROTOCOL-ADMINISTRATOR tx-sender)
(define-constant ERROR-RESOURCE-NOT-LOCATED (err u401))
(define-constant ERROR-DUPLICATE-RESOURCE-ENTRY (err u402))  
(define-constant ERROR-INVALID-DATA-FORMAT (err u403))
(define-constant ERROR-PARAMETER-OUT-OF-RANGE (err u404))
(define-constant ERROR-AUTHORIZATION-FAILURE (err u405))
(define-constant ERROR-INSUFFICIENT-PERMISSIONS (err u406))
(define-constant ERROR-ADMINISTRATOR-ONLY (err u407))
(define-constant ERROR-OPERATION-NOT-PERMITTED (err u408))

;; ============================================================================
;; GLOBAL PROTOCOL STATE MANAGEMENT
;; ============================================================================

(define-data-var compilation-sequence-tracker uint u0)
(define-data-var resource-identification-tracker uint u0)

;; ============================================================================
;; COMPREHENSIVE DATA STORAGE ARCHITECTURE
;; ============================================================================

;; Primary creative work repository with full metadata schema
(define-map creative-work-repository
    {resource-identifier: uint}
    {
        work-designation: (string-ascii 64),
        originator: (string-ascii 32),
        rights-holder: principal,
        temporal-duration: uint,
        registration-epoch: uint,
        content-category: (string-ascii 32),
        metadata-descriptors: (list 8 (string-ascii 24))
    }
)

;; User authorization and access control matrix
(define-map access-authorization-matrix
    {resource-identifier: uint, authorized-entity: principal}
    {authorization-status: bool}
)

;; Curated collection management infrastructure
(define-map curated-collection-registry
    {collection-identifier: uint}
    {
        collection-designation: (string-ascii 64),
        collection-synopsis: (string-ascii 256),
        collection-maintainer: principal,
        thematic-classification: (string-ascii 32),
        establishment-epoch: uint,
        modification-epoch: uint,
        included-resource-count: uint,
        community-contribution-enabled: bool
    }
)

;; Collection participant tracking and role management
(define-map collection-participant-registry
    {collection-identifier: uint, participant-entity: principal}
    {
        participation-status: bool,
        enrollment-epoch: uint,
        maintainer-privileges: bool
    }
)

;; Resource-to-collection association mapping
(define-map collection-resource-associations
    {collection-identifier: uint, resource-identifier: uint}
    {
        contributing-entity: principal,
        association-epoch: uint
    }
)

;; Individual user portfolio management system
(define-map individual-portfolio-registry
    {portfolio-owner: principal, portfolio-identifier: uint}
    {
        portfolio-designation: (string-ascii 64),
        portfolio-narrative: (string-ascii 128),
        creation-epoch: uint,
        modification-epoch: uint,
        contained-resource-count: uint,
        public-accessibility: bool
    }
)

;; Portfolio content organization and sequencing
(define-map portfolio-content-mapping
    {portfolio-curator: principal, portfolio-identifier: uint, resource-identifier: uint}
    {
        inclusion-epoch: uint,
        sequential-position: uint
    }
)

;; Portfolio sequence generation for users
(define-map user-portfolio-counters
    {portfolio-curator: principal}
    {subsequent-portfolio-identifier: uint}
)

;; Authorization transaction historical record
(define-map authorization-transaction-log
    {resource-identifier: uint, authorization-grantor: principal, authorization-recipient: principal}
    {
        grant-establishment-epoch: uint,
        revocation-epoch: uint,
        current-validity: bool
    }
)

;; Community evaluation and rating system
(define-map community-evaluation-registry
    {resource-identifier: uint, evaluating-entity: principal}
    {
        evaluation-score: uint,
        evaluation-commentary: (optional (string-ascii 256)),
        recent-modification-epoch: uint,
        initial-evaluation-epoch: uint
    }
)

;; Aggregate evaluation metrics compilation
(define-map evaluation-statistical-summary
    {resource-identifier: uint}
    {
        total-evaluation-count: uint,
        most-recent-evaluation-epoch: uint
    }
)

;; ============================================================================
;; INTERNAL UTILITY FUNCTION LIBRARY
;; ============================================================================

;; Resource existence verification utility
(define-private (verify-resource-existence (resource-identifier uint))
    (is-some (map-get? creative-work-repository {resource-identifier: resource-identifier}))
)

;; Resource temporal duration extraction utility  
(define-private (extract-resource-duration (resource-identifier uint))
    (default-to u0 
        (get temporal-duration 
            (map-get? creative-work-repository {resource-identifier: resource-identifier})
        )
    )
)

;; Metadata descriptor validation utility
(define-private (validate-descriptor (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Comprehensive metadata validation utility
(define-private (validate-metadata-collection (descriptors (list 8 (string-ascii 24))))
    (and
        (> (len descriptors) u0)
        (<= (len descriptors) u8)
        (is-eq (len (filter validate-descriptor descriptors)) (len descriptors))
    )
)

;; Rights ownership verification utility
(define-private (confirm-rights-ownership (resource-identifier uint) (claimed-owner principal))
    (match (map-get? creative-work-repository {resource-identifier: resource-identifier})
        resource-information (is-eq (get rights-holder resource-information) claimed-owner)
        false
    )
)

;; Portfolio sequence generation utility
(define-private (generate-next-portfolio-identifier (portfolio-curator principal))
    (get subsequent-portfolio-identifier (default-to {subsequent-portfolio-identifier: u0} 
        (map-get? user-portfolio-counters {portfolio-curator: portfolio-curator})))
)

;; ============================================================================
;; PRIMARY PROTOCOL INTERFACE FUNCTIONS
;; ============================================================================

;; Community evaluation submission interface
(define-public (submit-community-evaluation 
        (resource-identifier uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization-matrix {resource-identifier: resource-identifier, authorized-entity: tx-sender})))
         (previous-evaluation (map-get? community-evaluation-registry {resource-identifier: resource-identifier, evaluating-entity: tx-sender})))

        ;; Comprehensive input validation sequence
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get rights-holder resource-information) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                ERROR-INSUFFICIENT-PERMISSIONS)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) ERROR-INVALID-DATA-FORMAT)

        ;; Commentary length validation when provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    ERROR-INVALID-DATA-FORMAT)
            true
        )

        ;; Evaluation record management
        (if (is-some previous-evaluation)
            ;; Modify existing evaluation record
            (map-set community-evaluation-registry
                {resource-identifier: resource-identifier, evaluating-entity: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    recent-modification-epoch: block-height,
                    initial-evaluation-epoch: (get initial-evaluation-epoch (unwrap! previous-evaluation ERROR-RESOURCE-NOT-LOCATED))
                }
            )
            ;; Establish new evaluation record
            (map-insert community-evaluation-registry
                {resource-identifier: resource-identifier, evaluating-entity: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    recent-modification-epoch: block-height,
                    initial-evaluation-epoch: block-height
                }
            )
        )

        ;; Statistical aggregation update
        (match (map-get? evaluation-statistical-summary {resource-identifier: resource-identifier})
            current-statistics (map-set evaluation-statistical-summary
                {resource-identifier: resource-identifier}
                (merge current-statistics {
                    total-evaluation-count: (if (is-some previous-evaluation) 
                                          (get total-evaluation-count current-statistics) 
                                          (+ (get total-evaluation-count current-statistics) u1)),
                    most-recent-evaluation-epoch: block-height
                })
            )
            (map-insert evaluation-statistical-summary
                {resource-identifier: resource-identifier}
                {
                    total-evaluation-count: u1,
                    most-recent-evaluation-epoch: block-height
                }
            )
        )

        (ok true)
    )
)

;; Creative work registration protocol
(define-public (establish-creative-work-registration 
        (work-designation (string-ascii 64))
        (originator (string-ascii 32))
        (temporal-duration uint)
        (content-category (string-ascii 32))
        (metadata-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((generated-resource-identifier (+ (var-get resource-identification-tracker) u1)))

        ;; Comprehensive parameter validation
        (asserts! (and (> (len work-designation) u0) (< (len work-designation) u65)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (and (> temporal-duration u0) (< temporal-duration u10000)) ERROR-PARAMETER-OUT-OF-RANGE)
        (asserts! (and (> (len content-category) u0) (< (len content-category) u33)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (validate-metadata-collection metadata-descriptors) ERROR-INVALID-DATA-FORMAT)

        ;; Repository record establishment
        (map-insert creative-work-repository
            {resource-identifier: generated-resource-identifier}
            {
                work-designation: work-designation,
                originator: originator,
                rights-holder: tx-sender,
                temporal-duration: temporal-duration,
                registration-epoch: block-height,
                content-category: content-category,
                metadata-descriptors: metadata-descriptors
            }
        )

        ;; Originator authorization establishment
        (map-insert access-authorization-matrix
            {resource-identifier: generated-resource-identifier, authorized-entity: tx-sender}
            {authorization-status: true}
        )

        ;; Counter advancement and identifier return
        (var-set resource-identification-tracker generated-resource-identifier)
        (ok generated-resource-identifier)
    )
)

;; Resource deregistration protocol
(define-public (remove-creative-work-registration (resource-identifier uint))
    (let
        ((resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority verification sequence
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get rights-holder resource-information) tx-sender) ERROR-AUTHORIZATION-FAILURE)

        ;; Repository record removal
        (map-delete creative-work-repository {resource-identifier: resource-identifier})
        (map-delete access-authorization-matrix {resource-identifier: resource-identifier, authorized-entity: tx-sender})
        (ok true)
    )
)

;; Rights ownership transfer protocol
(define-public (execute-rights-transfer (resource-identifier uint) (successor-rights-holder principal))
    (let
        ((resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority verification sequence
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get rights-holder resource-information) tx-sender) ERROR-AUTHORIZATION-FAILURE)

        ;; Rights holder modification
        (map-set creative-work-repository
            {resource-identifier: resource-identifier}
            (merge resource-information {rights-holder: successor-rights-holder})
        )
        (ok true)
    )
)

;; Resource metadata modification protocol
(define-public (modify-resource-metadata 
        (resource-identifier uint) 
        (updated-designation (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority verification and parameter validation
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get rights-holder resource-information) tx-sender) ERROR-AUTHORIZATION-FAILURE)
        (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERROR-PARAMETER-OUT-OF-RANGE)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (validate-metadata-collection updated-descriptors) ERROR-INVALID-DATA-FORMAT)

        ;; Metadata modification execution
        (map-set creative-work-repository
            {resource-identifier: resource-identifier}
            (merge resource-information {
                work-designation: updated-designation,
                temporal-duration: updated-duration,
                content-category: updated-category,
                metadata-descriptors: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Portfolio resource inclusion protocol
(define-public (include-resource-in-portfolio 
        (portfolio-identifier uint)
        (resource-identifier uint)
    )
    (let
        ((portfolio-information (unwrap! (map-get? individual-portfolio-registry {portfolio-owner: tx-sender, portfolio-identifier: portfolio-identifier}) ERROR-RESOURCE-NOT-LOCATED))
         (resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization-matrix {resource-identifier: resource-identifier, authorized-entity: tx-sender}))))

        ;; Comprehensive verification sequence
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get rights-holder resource-information) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                ERROR-INSUFFICIENT-PERMISSIONS)

        ;; Duplication prevention check
        (asserts! (is-none (map-get? portfolio-content-mapping {portfolio-curator: tx-sender, portfolio-identifier: portfolio-identifier, resource-identifier: resource-identifier})) 
                 ERROR-DUPLICATE-RESOURCE-ENTRY)

        (ok true)
    )
)

;; Access authorization grant protocol
(define-public (establish-resource-authorization 
        (resource-identifier uint)
        (authorization-recipient principal)
    )
    (let
        ((resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority verification and parameter validation
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get rights-holder resource-information) tx-sender) ERROR-AUTHORIZATION-FAILURE)
        (asserts! (not (is-eq tx-sender authorization-recipient)) ERROR-INVALID-DATA-FORMAT)

        ;; Existing authorization verification
        (asserts! (is-none (map-get? access-authorization-matrix {resource-identifier: resource-identifier, authorized-entity: authorization-recipient})) 
                 ERROR-DUPLICATE-RESOURCE-ENTRY)

        ;; Authorization record establishment
        (map-insert access-authorization-matrix
            {resource-identifier: resource-identifier, authorized-entity: authorization-recipient}
            {authorization-status: true}
        )

        ;; Transaction log record establishment
        (map-insert authorization-transaction-log
            {resource-identifier: resource-identifier, authorization-grantor: tx-sender, authorization-recipient: authorization-recipient}
            {
                grant-establishment-epoch: block-height,
                revocation-epoch: u0,
                current-validity: true
            }
        )

        (ok true)
    )
)

;; Access authorization revocation protocol
(define-public (revoke-resource-authorization 
        (resource-identifier uint)
        (authorization-recipient principal)
    )
    (let
        ((resource-information (unwrap! (map-get? creative-work-repository {resource-identifier: resource-identifier}) ERROR-RESOURCE-NOT-LOCATED))
         (authorization-log (unwrap! (map-get? authorization-transaction-log {resource-identifier: resource-identifier, authorization-grantor: tx-sender, authorization-recipient: authorization-recipient}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority verification and status validation
        (asserts! (verify-resource-existence resource-identifier) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get rights-holder resource-information) tx-sender) ERROR-AUTHORIZATION-FAILURE)
        (asserts! (get current-validity authorization-log) ERROR-INSUFFICIENT-PERMISSIONS)

        (ok true)
    )
)


