;; Quantum Archivum

;; Authority Configuration
(define-constant VAULT_SUPERVISOR tx-sender) ;; System supervisor with administrative privileges

;; Registry Framework
(define-data-var asset-counter uint u0) ;; Sequential identifier generator for assets
(define-map permission-registry
  { identifier: uint, entity: principal } ;; Composite key: Asset ID and entity principal
  { 
    authorized: bool,                   ;; Entity permission status
    grantor: principal,                 ;; Authority who granted permission
    timestamp: uint                     ;; Block height of permission assignment
  }
)

;; User Preferences Framework
(define-map pinned-assets
  { entity: principal, identifier: uint }  ;; Composite key: Entity and asset ID
  {
    pinned-height: uint,                 ;; Block height when pinned
    last-interaction: uint              ;; Block height of latest interaction
  }
)

(define-map asset-registry
  { identifier: uint } ;; Primary key: Asset identifier
  {
    descriptor: (string-ascii 64),       ;; Human-readable asset descriptor
    custodian: principal,                ;; Custodian address
    volume: uint,                        ;; Asset data volume
    registration-height: uint,           ;; Block height at registration
    collection: (string-ascii 32),       ;; Collection designation
    summary: (string-ascii 128),         ;; Descriptive summary
    attributes: (list 10 (string-ascii 32)) ;; Asset classification attributes
  }
)


;; Response Signals
(define-constant SIGNAL_ASSET_UNAVAILABLE (err u301)) ;; Signal when requested asset cannot be located
(define-constant SIGNAL_ASSET_ALREADY_EXISTS (err u302)) ;; Signal when attempting to register existing asset
(define-constant SIGNAL_DESCRIPTOR_INVALID (err u303)) ;; Signal for invalid asset descriptor
(define-constant SIGNAL_VOLUME_INVALID (err u304)) ;; Signal for unacceptable asset volume
(define-constant SIGNAL_PERMISSION_DENIED (err u305)) ;; Signal for operations without proper authorization
(define-constant SIGNAL_COLLECTION_INVALID (err u306)) ;; Signal for invalid collection designation
(define-constant SIGNAL_OPERATION_FORBIDDEN (err u307)) ;; Signal for operations that violate system rules
(define-constant SIGNAL_CREDENTIALS_REJECTED (err u308)) ;; Signal for rejected credential verification
(define-constant SIGNAL_SHARING_INVALID (err u309)) ;; Signal for improper sharing configuration
(define-constant SIGNAL_ENTITY_INVALID (err u310)) ;; Signal for invalid entity designation
(define-constant SIGNAL_ALREADY_PINNED (err u311)) ;; Signal when asset is already pinned
(define-constant SIGNAL_NOT_PINNED (err u312)) ;; Signal when asset is not currently pinned


;; Internal Utility Functions

;; Verify asset existence
(define-private (asset-exists? (identifier uint))
  (is-some (map-get? asset-registry { identifier: identifier }))
)

;; Verify custodial authority
(define-private (is-valid-custodian? (identifier uint) (entity principal))
  (match (map-get? asset-registry { identifier: identifier })
    asset-data (is-eq (get custodian asset-data) entity)
    false
  )
)

(define-private (validate-entity (entity principal))
  (not (is-eq entity 'ST000000000000000000002AMW42H))
)

;; Verify read permission
(define-private (has-permission? (identifier uint) (entity principal))
  (match (map-get? permission-registry { identifier: identifier, entity: entity })
    permission-data (get authorized permission-data)
    false
  )
)

;; Check if asset is pinned by entity
(define-private (is-pinned? (identifier uint) (entity principal))
  (is-some (map-get? pinned-assets { entity: entity, identifier: identifier }))
)

;; Retrieve asset volume
(define-private (get-asset-volume (identifier uint))
  (default-to u0 
    (get volume 
      (map-get? asset-registry { identifier: identifier })
    )
  )
)

;; Attribute Validation Functions

;; Validate single attribute
(define-private (validate-attribute (attribute (string-ascii 32)))
  (and 
    (> (len attribute) u0)
    (< (len attribute) u33)
  )
)

;; Validate attribute collection
(define-private (validate-attribute-collection (attributes (list 10 (string-ascii 32))))
  (and
    (> (len attributes) u0)
    (<= (len attributes) u10)
    (is-eq (len (filter validate-attribute attributes)) (len attributes))
  )
)

;; Public Interface Functions

;; Register a new digital asset
(define-public (register-asset (descriptor (string-ascii 64)) (volume uint) (collection (string-ascii 32)) (summary (string-ascii 128)) (attributes (list 10 (string-ascii 32))))
  (let
    (
      (new-identifier (+ (var-get asset-counter) u1))
    )
    ;; Input validation
    (asserts! (> (len descriptor) u0) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (< (len descriptor) u65) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (> volume u0) SIGNAL_VOLUME_INVALID)
    (asserts! (< volume u1000000000) SIGNAL_VOLUME_INVALID)
    (asserts! (> (len collection) u0) SIGNAL_COLLECTION_INVALID)
    (asserts! (< (len collection) u33) SIGNAL_COLLECTION_INVALID)
    (asserts! (> (len summary) u0) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (< (len summary) u129) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (validate-attribute-collection attributes) SIGNAL_DESCRIPTOR_INVALID)

    ;; Create asset record
    (map-insert asset-registry
      { identifier: new-identifier }
      {
        descriptor: descriptor,
        custodian: tx-sender,
        volume: volume,
        registration-height: block-height,
        collection: collection,
        summary: summary,
        attributes: attributes
      }
    )

    ;; Establish custodian permissions
    (map-insert permission-registry
      { identifier: new-identifier, entity: tx-sender }
      { 
        authorized: true,
        grantor: tx-sender,
        timestamp: block-height
      }
    )
    (var-set asset-counter new-identifier) ;; Update identifier sequence
    (ok new-identifier)
  )
)

;; Pin asset to personal collection
(define-public (pin-asset (identifier uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
    )
    ;; Verify asset existence and access rights
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (has-permission? identifier tx-sender) SIGNAL_CREDENTIALS_REJECTED)
    (asserts! (not (is-pinned? identifier tx-sender)) SIGNAL_ALREADY_PINNED)

    ;; Create pin record
    (map-insert pinned-assets
      { entity: tx-sender, identifier: identifier }
      {
        pinned-height: block-height,
        last-interaction: block-height
      }
    )
    (ok true)
  )
)

;; Remove pin from personal collection
(define-public (unpin-asset (identifier uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
    )
    ;; Verify asset existence and pin status
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (is-pinned? identifier tx-sender) SIGNAL_NOT_PINNED)

    ;; Remove pin record
    (map-delete pinned-assets { entity: tx-sender, identifier: identifier })
    (ok true)
  )
)

;; Query pin status
(define-read-only (verify-pin-status (identifier uint))
  (ok (is-pinned? identifier tx-sender))
)

;; Grant permission to specified entity
(define-public (grant-permission (identifier uint) (entity principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
    )
    ;; Verify asset existence and ownership
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (is-valid-custodian? identifier tx-sender) SIGNAL_PERMISSION_DENIED)
    (asserts! (not (is-eq entity tx-sender)) SIGNAL_SHARING_INVALID)

    ;; Create permission record
    (map-set permission-registry
      { identifier: identifier, entity: entity }
      { 
        authorized: true,
        grantor: tx-sender,
        timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke permission from specified entity
(define-public (revoke-permission (identifier uint) (entity principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
      (permission-data (unwrap! (map-get? permission-registry { identifier: identifier, entity: entity }) SIGNAL_PERMISSION_DENIED))
    )
    ;; Verify asset existence and ownership
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (is-valid-custodian? identifier tx-sender) SIGNAL_PERMISSION_DENIED)
    (asserts! (not (is-eq entity tx-sender)) SIGNAL_SHARING_INVALID)

    ;; Remove permission record
    (map-delete permission-registry { identifier: identifier, entity: entity })
    ;; Also remove pin if present
    (if (is-pinned? identifier entity)
      (map-delete pinned-assets { entity: entity, identifier: identifier })
      true
    )
    (ok true)
  )
)

;; Query permission status
(define-read-only (verify-permission (identifier uint) (entity principal))
  (ok (has-permission? identifier entity))
)

;; Transfer custodianship
(define-public (transfer-custodianship (identifier uint) (new-custodian principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
    )
    ;; Verify ownership, asset existence, and new custodian
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (is-valid-custodian? identifier tx-sender) SIGNAL_PERMISSION_DENIED)
    (asserts! (not (is-eq new-custodian tx-sender)) SIGNAL_SHARING_INVALID)
    (asserts! (validate-entity new-custodian) SIGNAL_ENTITY_INVALID)

    ;; Update custodianship
    (map-set asset-registry
      { identifier: identifier }
      (merge asset-data { custodian: new-custodian })
    )

    ;; Establish new custodian permissions
    (map-set permission-registry
      { identifier: identifier, entity: new-custodian }
      {
        authorized: true,
        grantor: tx-sender,
        timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Update asset information
(define-public (update-asset (identifier uint) (updated-descriptor (string-ascii 64)) (updated-volume uint) (updated-collection (string-ascii 32)) (updated-summary (string-ascii 128)) (updated-attributes (list 10 (string-ascii 32))))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
    )
    ;; Verify custodianship and inputs
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (is-eq (get custodian asset-data) tx-sender) SIGNAL_PERMISSION_DENIED)
    (asserts! (> (len updated-descriptor) u0) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (< (len updated-descriptor) u65) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (> updated-volume u0) SIGNAL_VOLUME_INVALID)
    (asserts! (< updated-volume u1000000000) SIGNAL_VOLUME_INVALID)
    (asserts! (> (len updated-collection) u0) SIGNAL_COLLECTION_INVALID)
    (asserts! (< (len updated-collection) u33) SIGNAL_COLLECTION_INVALID)
    (asserts! (> (len updated-summary) u0) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (< (len updated-summary) u129) SIGNAL_DESCRIPTOR_INVALID)
    (asserts! (validate-attribute-collection updated-attributes) SIGNAL_DESCRIPTOR_INVALID)

    ;; Update asset record
    (map-set asset-registry
      { identifier: identifier }
      (merge asset-data { 
        descriptor: updated-descriptor, 
        volume: updated-volume, 
        collection: updated-collection, 
        summary: updated-summary, 
        attributes: updated-attributes 
      })
    )
    (ok true)
  )
)

;; Remove asset from registry
(define-public (remove-asset (identifier uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { identifier: identifier }) SIGNAL_ASSET_UNAVAILABLE))
    )
    ;; Verify custodianship and existence
    (asserts! (asset-exists? identifier) SIGNAL_ASSET_UNAVAILABLE)
    (asserts! (is-eq (get custodian asset-data) tx-sender) SIGNAL_PERMISSION_DENIED)

    ;; Remove asset record
    (map-delete asset-registry { identifier: identifier })
    (ok true)
  )
)

