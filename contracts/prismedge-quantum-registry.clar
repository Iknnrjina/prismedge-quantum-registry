;; PrismEdge-Registry - Prism-themed edge registry
;; Comprehensive framework for managing quantum-enhanced digital collections
;; Enables creators to mint, organize, and distribute their digital works
;; Built on Clarity for decentralized and transparent asset management

;; ------------------------------------------------------------
;; Error Code Definitions and Protocol Constants
;; ------------------------------------------------------------
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)  
(define-constant INVALID-ENTRY-ERROR (err u301))
(define-constant DUPLICATE-RECORD-ERROR (err u302)) 
(define-constant INVALID-IDENTIFIER-ERROR (err u303)) 
(define-constant SIZE-CONSTRAINT-ERROR (err u304)) 
(define-constant AUTHENTICATION-FAILURE (err u305)) 
(define-constant PERMISSION-DENIED-ERROR (err u306))
(define-constant ADMIN-RESTRICTED-ERROR (err u307))
(define-constant OPERATION-FORBIDDEN (err u308))  

;; ------------------------------------------------------------
;; Global State Variables and Tracking Counters
;; ------------------------------------------------------------
(define-data-var quantum-asset-sequence uint u0)  
(define-data-var collection-sequence-counter uint u0)   

;; ------------------------------------------------------------
;; Asset Permission and Access Control Maps
;; ------------------------------------------------------------

;; Tracks viewer permissions for quantum assets
(define-map quantum-access-control
    {quantum-id: uint, accessor: principal}  
    {access-authorized: bool}  
)

;; Records permission granting and revocation history
(define-map access-chronicle
    {quantum-id: uint, authorizer: principal, beneficiary: principal}  
    {
        authorization-height: uint,      
        revocation-height: uint,     
        currently-active: bool     
    }
)

;; ------------------------------------------------------------
;; User-Generated Content and Feedback Systems
;; ------------------------------------------------------------

;; Stores user evaluations and commentary on assets
(define-map quantum-evaluations
    {quantum-id: uint, evaluator: principal}  
    {
        score: uint,                         
        commentary: (optional (string-ascii 256)), 
        most-recent-update: uint,              
        initial-evaluation-height: uint              
    }
)

;; Aggregates evaluation statistics per asset
(define-map evaluation-statistics
    {quantum-id: uint}  
    {
        total-evaluations: uint,        
        most-recent-evaluation: uint  
    }
)

;; ------------------------------------------------------------
;; Personal Collection Management Infrastructure
;; ------------------------------------------------------------

;; Tracks collection counters for individual curators
(define-map curator-collection-tracking
    {collection-owner: principal}  
    {current-collection-index: uint}  
)

;; Stores metadata for user-created collections
(define-map personal-collections
    {collection-owner: principal, collection-index: uint}  
    {
        collection-title: (string-ascii 64),           
        collection-overview: (string-ascii 128),     
        creation-height: uint,                 
        modification-height: uint,           
        asset-quantity: uint,                    
        public-visibility: bool                
    }
)

;; Maps assets to their position within collections
(define-map collection-asset-mapping
    {collection-owner: principal, collection-index: uint, quantum-id: uint}  
    {
        addition-height: uint,  
        position-index: uint     
    }
)

;; ------------------------------------------------------------
;; Collaborative Group Management System
;; ------------------------------------------------------------

;; Registry for collaborative asset groups
(define-map collaborative-groups
    {group-identifier: uint}  
    {
        group-designation: (string-ascii 64),            
        group-description: (string-ascii 256),        
        group-founder: principal,              
        thematic-category: (string-ascii 32),           
        foundation-height: uint,              
        modification-height: uint,                 
        asset-count: uint,                   
        open-collaboration: bool            
    }
)

;; Tracks participants in collaborative groups
(define-map group-membership
    {group-identifier: uint, member: principal}  
    {
        membership-active: bool,       
        joining-height: uint,         
        founder-status: bool      
    }
)

;; Maps assets within collaborative groups
(define-map group-asset-registry
    {group-identifier: uint, quantum-id: uint}  
    {
        asset-contributor: principal,     
        integration-height: uint       
    }
)

;; ------------------------------------------------------------
;; Primary Asset Registry and Metadata Storage
;; ------------------------------------------------------------

;; Central repository for all quantum assets
(define-map quantum-registry
    {quantum-id: uint}  
    {
        asset-designation: (string-ascii 64),           
        originator-name: (string-ascii 32),         
        ownership-principal: principal,            
        content-magnitude: uint,               
        minting-timestamp: uint,       
        asset-taxonomy: (string-ascii 32),  
        descriptor-labels: (list 8 (string-ascii 24))  
    }
)

;; ------------------------------------------------------------
;; Internal Validation and Utility Functions
;; ------------------------------------------------------------

;; Validates existence of quantum asset in registry
(define-private (quantum-asset-exists (quantum-id uint))
    (is-some (map-get? quantum-registry {quantum-id: quantum-id}))
)

;; Confirms ownership rights for specified asset
(define-private (validate-ownership-rights (quantum-id uint) (claimant principal))
    (match (map-get? quantum-registry {quantum-id: quantum-id})
        asset-record (is-eq (get ownership-principal asset-record) claimant)
        false
    )
)

;; Extracts content magnitude from asset record
(define-private (extract-content-magnitude (quantum-id uint))
    (default-to u0 
        (get content-magnitude 
            (map-get? quantum-registry {quantum-id: quantum-id})
        )
    )
)

;; Validates individual descriptor label format
(define-private (validate-descriptor-label (label (string-ascii 24)))
    (and 
        (> (len label) u0)
        (< (len label) u25)
    )
)

;; Validates complete descriptor label collection
(define-private (validate-descriptor-collection (labels (list 8 (string-ascii 24))))
    (and
        (> (len labels) u0)
        (<= (len labels) u8)
        (is-eq (len (filter validate-descriptor-label labels)) (len labels))
    )
)

;; Retrieves most recent collection identifier for curator
(define-private (fetch-current-collection-index (curator principal))
    (get current-collection-index (default-to {current-collection-index: u0} 
        (map-get? curator-collection-tracking {collection-owner: curator})))
)

;; Prepares asset data structure for batch operations
(define-private (format-asset-identifier (quantum-id uint))
    {quantum-id: quantum-id}
)

;; Integrates asset into collaborative group during batch processing
(define-private (integrate-group-asset (asset-record {quantum-id: uint}))
    (let
        ((quantum-id (get quantum-id asset-record)))
        (and 
            (quantum-asset-exists quantum-id)
            (map-insert group-asset-registry
                {group-identifier: (var-get collection-sequence-counter), quantum-id: quantum-id}
                {
                    asset-contributor: tx-sender,
                    integration-height: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Core Asset Management Functions
;; ------------------------------------------------------------

;; Mints new quantum asset with comprehensive metadata
(define-public (mint-quantum-asset 
        (asset-designation (string-ascii 64))
        (originator-name (string-ascii 32))
        (content-magnitude uint)
        (asset-taxonomy (string-ascii 32))
        (descriptor-labels (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-quantum-id (+ (var-get quantum-asset-sequence) u1)))

        ;; Comprehensive input validation
        (asserts! (and (> (len asset-designation) u0) (< (len asset-designation) u65)) INVALID-IDENTIFIER-ERROR)
        (asserts! (and (> (len originator-name) u0) (< (len originator-name) u33)) INVALID-IDENTIFIER-ERROR)
        (asserts! (and (> content-magnitude u0) (< content-magnitude u10000)) SIZE-CONSTRAINT-ERROR)
        (asserts! (and (> (len asset-taxonomy) u0) (< (len asset-taxonomy) u33)) INVALID-IDENTIFIER-ERROR)
        (asserts! (validate-descriptor-collection descriptor-labels) INVALID-IDENTIFIER-ERROR)

        ;; Register quantum asset in primary registry
        (map-insert quantum-registry
            {quantum-id: fresh-quantum-id}
            {
                asset-designation: asset-designation,
                originator-name: originator-name,
                ownership-principal: tx-sender,
                content-magnitude: content-magnitude,
                minting-timestamp: block-height,
                asset-taxonomy: asset-taxonomy,
                descriptor-labels: descriptor-labels
            }
        )

        ;; Initialize creator access permissions
        (map-insert quantum-access-control
            {quantum-id: fresh-quantum-id, accessor: tx-sender}
            {access-authorized: true}
        )

        ;; Increment sequence counter and return identifier
        (var-set quantum-asset-sequence fresh-quantum-id)
        (ok fresh-quantum-id)
    )
)

;; Permanently removes quantum asset from registry
(define-public (destroy-quantum-asset (quantum-id uint))
    (let
        ((asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR)))

        ;; Validate asset existence and ownership
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE)

        ;; Remove asset and associated permissions
        (map-delete quantum-registry {quantum-id: quantum-id})
        (map-delete quantum-access-control {quantum-id: quantum-id, accessor: tx-sender})
        (ok true)
    )
)

;; Transfers ownership to new principal
(define-public (transfer-quantum-ownership (quantum-id uint) (recipient principal))
    (let
        ((asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR)))

        ;; Validate ownership and asset existence
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE)

        ;; Execute ownership transfer
        (map-set quantum-registry
            {quantum-id: quantum-id}
            (merge asset-record {ownership-principal: recipient})
        )
        (ok true)
    )
)

;; Authorizes asset access for specified principal
(define-public (authorize-quantum-access 
        (quantum-id uint)
        (beneficiary principal)
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR)))

        ;; Validate ownership and prevent self-authorization
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (not (is-eq tx-sender beneficiary)) INVALID-IDENTIFIER-ERROR)

        ;; Check for existing authorization
        (asserts! (is-none (map-get? quantum-access-control {quantum-id: quantum-id, accessor: beneficiary})) 
                 DUPLICATE-RECORD-ERROR)

        ;; Grant access authorization
        (map-insert quantum-access-control
            {quantum-id: quantum-id, accessor: beneficiary}
            {access-authorized: true}
        )

        ;; Document authorization history
        (map-insert access-chronicle
            {quantum-id: quantum-id, authorizer: tx-sender, beneficiary: beneficiary}
            {
                authorization-height: block-height,
                revocation-height: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted access authorization
(define-public (revoke-quantum-access 
        (quantum-id uint)
        (beneficiary principal)
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR))
         (authorization-record (unwrap! (map-get? access-chronicle {quantum-id: quantum-id, authorizer: tx-sender, beneficiary: beneficiary}) INVALID-ENTRY-ERROR)))

        ;; Validate ownership and active authorization
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (get currently-active authorization-record) PERMISSION-DENIED-ERROR)

        (ok true)
    )
)

;; Updates comprehensive asset metadata
(define-public (modify-quantum-metadata 
        (quantum-id uint) 
        (updated-designation (string-ascii 64)) 
        (updated-magnitude uint) 
        (updated-taxonomy (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR)))

        ;; Validate ownership and input parameters
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) INVALID-IDENTIFIER-ERROR)
        (asserts! (and (> updated-magnitude u0) (< updated-magnitude u10000)) SIZE-CONSTRAINT-ERROR)
        (asserts! (and (> (len updated-taxonomy) u0) (< (len updated-taxonomy) u33)) INVALID-IDENTIFIER-ERROR)
        (asserts! (validate-descriptor-collection updated-descriptors) INVALID-IDENTIFIER-ERROR)

        ;; Apply metadata updates
        (map-set quantum-registry
            {quantum-id: quantum-id}
            (merge asset-record {
                asset-designation: updated-designation,
                content-magnitude: updated-magnitude,
                asset-taxonomy: updated-taxonomy,
                descriptor-labels: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Integrates asset into personal collection
(define-public (integrate-collection-asset 
        (collection-index uint)
        (quantum-id uint)
    )
    (let
        ((collection-record (unwrap! (map-get? personal-collections {collection-owner: tx-sender, collection-index: collection-index}) INVALID-ENTRY-ERROR))
         (asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR))
         (access-status (default-to {access-authorized: false} (map-get? quantum-access-control {quantum-id: quantum-id, accessor: tx-sender}))))

        ;; Validate asset existence and access permissions
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get access-authorized access-status)
                  ) 
                PERMISSION-DENIED-ERROR)

        ;; Prevent duplicate integration
        (asserts! (is-none (map-get? collection-asset-mapping {collection-owner: tx-sender, collection-index: collection-index, quantum-id: quantum-id})) 
                 DUPLICATE-RECORD-ERROR)

        (ok true)
    )
)

;; Records comprehensive user evaluation for asset
(define-public (record-quantum-evaluation 
        (quantum-id uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-registry {quantum-id: quantum-id}) INVALID-ENTRY-ERROR))
         (access-status (default-to {access-authorized: false} (map-get? quantum-access-control {quantum-id: quantum-id, accessor: tx-sender})))
         (previous-evaluation (map-get? quantum-evaluations {quantum-id: quantum-id, evaluator: tx-sender})))

        ;; Validate access permissions and score range
        (asserts! (quantum-asset-exists quantum-id) INVALID-ENTRY-ERROR)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get access-authorized access-status)
                  ) 
                PERMISSION-DENIED-ERROR)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) INVALID-IDENTIFIER-ERROR)

        ;; Validate commentary length constraints
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    INVALID-IDENTIFIER-ERROR)
            true
        )

        ;; Store or update evaluation record
        (if (is-some previous-evaluation)
            ;; Update existing evaluation
            (map-set quantum-evaluations
                {quantum-id: quantum-id, evaluator: tx-sender}
                {
                    score: evaluation-score,
                    commentary: evaluation-commentary,
                    most-recent-update: block-height,
                    initial-evaluation-height: (get initial-evaluation-height (unwrap! previous-evaluation INVALID-ENTRY-ERROR))
                }
            )
            ;; Create new evaluation record
            (map-insert quantum-evaluations
                {quantum-id: quantum-id, evaluator: tx-sender}
                {
                    score: evaluation-score,
                    commentary: evaluation-commentary,
                    most-recent-update: block-height,
                    initial-evaluation-height: block-height
                }
            )
        )

        ;; Update aggregated evaluation statistics
        (match (map-get? evaluation-statistics {quantum-id: quantum-id})
            current-statistics (map-set evaluation-statistics
                {quantum-id: quantum-id}
                (merge current-statistics {
                    total-evaluations: (if (is-some previous-evaluation) 
                                      (get total-evaluations current-statistics) 
                                      (+ (get total-evaluations current-statistics) u1)),
                    most-recent-evaluation: block-height
                })
            )
            (map-insert evaluation-statistics
                {quantum-id: quantum-id}
                {
                    total-evaluations: u1,
                    most-recent-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establishes collaborative asset group with initial members
(define-public (establish-collaborative-group
        (group-designation (string-ascii 64))
        (group-description (string-ascii 256))
        (thematic-category (string-ascii 32))
        (founding-assets (list 20 uint))
        (enable-open-collaboration bool)
    )
    (let
        ((fresh-group-id (+ (var-get collection-sequence-counter) u1))
         (verified-assets (filter quantum-asset-exists founding-assets)))

        ;; Validate input parameters
        (asserts! (and (> (len group-designation) u0) (< (len group-designation) u65)) INVALID-IDENTIFIER-ERROR)
        (asserts! (and (> (len group-description) u0) (< (len group-description) u257)) INVALID-IDENTIFIER-ERROR)
        (asserts! (and (> (len thematic-category) u0) (< (len thematic-category) u33)) INVALID-IDENTIFIER-ERROR)

        ;; Register group founder as member
        (map-insert group-membership
            {group-identifier: fresh-group-id, member: tx-sender}
            {
                membership-active: true,
                joining-height: block-height,
                founder-status: true
            }
        )

        ;; Integrate verified assets into group
        (map integrate-group-asset (map format-asset-identifier verified-assets))

        ;; Update group sequence counter
        (var-set collection-sequence-counter fresh-group-id)

        (ok fresh-group-id)
    )
)

