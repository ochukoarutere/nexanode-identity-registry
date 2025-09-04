;; Nexanode Identity Registry Protocol

;; =======================================
;; System Configuration Parameters
;; =======================================

;; Administrative authority for protocol operations
(define-constant PROTOCOL-ADMIN tx-sender)

;; Error response definitions for operation validation

(define-constant ERR-IDENTITY-DUPLICATE (err u502))
(define-constant ERR-INPUT-INVALID (err u503))
(define-constant ERR-ACCESS-RESTRICTED (err u500))
(define-constant ERR-RECORD-MISSING (err u501))
(define-constant ERR-OWNERSHIP-VIOLATION (err u504))

;; =======================================
;; Data Storage Architecture
;; =======================================

;; Global registry counter for tracking total registered identities
(define-data-var registered-entity-count uint u0)

;; Core identity storage repository containing complete profile information
(define-map nexanode-entity-registry
  { entity-id: uint }
  {
    display-handle: (string-ascii 50),
    blockchain-address: principal,
    registration-block: uint,
    description-content: (string-ascii 160),
    classification-tags: (list 5 (string-ascii 30))
  }
)

;; Activity tracking system for engagement metrics and behavioral analysis
(define-map entity-engagement-tracker
  { entity-id: uint }
  {
    last-interaction: uint,
    interaction-count: uint,
    current-activity: (string-ascii 50)
  }
)

;; Access control framework managing information disclosure permissions
(define-map visibility-control-framework
  { entity-id: uint, observer-principal: principal }
  { access-authorized: bool }
)

;; =======================================
;; Validation Framework
;; =======================================

;; Confirms entity registration status in the protocol
(define-private (validate-entity-registration (entity-id uint))
  (is-some (map-get? nexanode-entity-registry { entity-id: entity-id }))
)

;; Individual classification tag validation routine
(define-private (verify-classification-tag (tag (string-ascii 30)))
  (and
    (> (len tag) u0)
    (< (len tag) u31)
  )
)

;; Complete tag collection validation for profile requirements
(define-private (validate-tag-collection (tags (list 5 (string-ascii 30))))
  (and
    (> (len tags) u0)
    (<= (len tags) u5)
    (is-eq (len (filter verify-classification-tag tags)) (len tags))
  )
)

;; Authority verification for profile modification operations
(define-private (confirm-entity-ownership (entity-id uint) (blockchain-address principal))
  (match (map-get? nexanode-entity-registry { entity-id: entity-id })
    entity-record (is-eq (get blockchain-address entity-record) blockchain-address)
    false
  )
)

;; =======================================
;; Primary Protocol Operations
;; =======================================

;; Establishes new entity identity within the registry system
(define-public (establish-nexanode-identity
    (display-handle (string-ascii 50)) 
    (description-content (string-ascii 160)) 
    (classification-tags (list 5 (string-ascii 30))))
  (let
    (
      (assigned-entity-id (+ (var-get registered-entity-count) u1))
    )
    ;; Input parameter validation sequence
    (asserts! (and (> (len display-handle) u0) (< (len display-handle) u51)) ERR-INPUT-INVALID)
    (asserts! (and (> (len description-content) u0) (< (len description-content) u161)) ERR-INPUT-INVALID)
    (asserts! (validate-tag-collection classification-tags) ERR-INPUT-INVALID)

    ;; Registry entry creation process
    (map-insert nexanode-entity-registry
      { entity-id: assigned-entity-id }
      {
        display-handle: display-handle,
        blockchain-address: tx-sender,
        registration-block: block-height,
        description-content: description-content,
        classification-tags: classification-tags
      }
    )

    ;; Default access permission initialization
    (map-insert visibility-control-framework
      { entity-id: assigned-entity-id, observer-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Registry counter increment operation
    (var-set registered-entity-count assigned-entity-id)
    (ok assigned-entity-id)
  )
)

;; Protocol interaction logging for analytics and tracking purposes
(define-public (log-entity-interaction (entity-id uint))
  (let
    (
      (current-metrics (default-to 
        { last-interaction: u0, interaction-count: u0, current-activity: "None" }
        (map-get? entity-engagement-tracker { entity-id: entity-id })))
    )
    (asserts! (validate-entity-registration entity-id) ERR-RECORD-MISSING)
    (map-set entity-engagement-tracker
      { entity-id: entity-id }
      {
        last-interaction: block-height,
        interaction-count: (+ (get interaction-count current-metrics) u1),
        current-activity: "interaction"
      }
    )
    (ok true)
  )
)

;; Classification tag modification interface for registered entities
(define-public (update-entity-classifications (entity-id uint) (revised-tags (list 5 (string-ascii 30))))
  (let
    (
      (entity-record (unwrap! (map-get? nexanode-entity-registry { entity-id: entity-id }) ERR-RECORD-MISSING))
    )
    ;; Entity existence and ownership verification
    (asserts! (validate-entity-registration entity-id) ERR-RECORD-MISSING)
    (asserts! (is-eq (get blockchain-address entity-record) tx-sender) ERR-OWNERSHIP-VIOLATION)
    (asserts! (validate-tag-collection revised-tags) ERR-INPUT-INVALID)

    ;; Classification update execution
    (map-set nexanode-entity-registry
      { entity-id: entity-id }
      (merge entity-record { classification-tags: revised-tags })
    )
    (ok true)
  )
)

;; Display handle modification function for identity customization
(define-public (revise-entity-handle (entity-id uint) (updated-handle (string-ascii 50)))
  (let
    (
      (entity-record (unwrap! (map-get? nexanode-entity-registry { entity-id: entity-id }) ERR-RECORD-MISSING))
    )
    ;; Authorization and existence validation
    (asserts! (validate-entity-registration entity-id) ERR-RECORD-MISSING)
    (asserts! (is-eq (get blockchain-address entity-record) tx-sender) ERR-OWNERSHIP-VIOLATION)

    ;; Handle update processing
    (map-set nexanode-entity-registry
      { entity-id: entity-id }
      (merge entity-record { display-handle: updated-handle })
    )
    (ok true)
  )
)

;; =======================================
;; Advanced Protocol Features
;; =======================================

;; Streamlined classification update pathway for efficiency
(define-public (rapid-classification-refresh (entity-id uint) (new-classifications (list 5 (string-ascii 30))))
  (begin
    (asserts! (validate-entity-registration entity-id) ERR-RECORD-MISSING)
    (asserts! (validate-tag-collection new-classifications) ERR-INPUT-INVALID)
    (map-set nexanode-entity-registry
      { entity-id: entity-id }
      (merge (unwrap! (map-get? nexanode-entity-registry { entity-id: entity-id }) ERR-RECORD-MISSING) 
             { classification-tags: new-classifications })
    )
    (ok "Classification system successfully updated")
  )
)

;; Access control enforcement mechanism for privacy management
(define-public (validate-entity-access (entity-id uint) (requesting-principal principal))
  (let
    (
      (entity-record (unwrap! (map-get? nexanode-entity-registry { entity-id: entity-id }) ERR-RECORD-MISSING))
    )
    ;; Access authorization verification process
    (asserts! (is-eq (get blockchain-address entity-record) requesting-principal) ERR-OWNERSHIP-VIOLATION)
    (ok true)
  )
)

;; Comprehensive entity profile modification system
(define-public (perform-complete-profile-revision (entity-id uint) (updated-handle (string-ascii 50)) 
                                          (updated-description (string-ascii 160)) (updated-classifications (list 5 (string-ascii 30))))
  (let
    (
      (entity-record (unwrap! (map-get? nexanode-entity-registry { entity-id: entity-id }) ERR-RECORD-MISSING))
    )
    ;; Comprehensive input validation and authorization check
    (asserts! (validate-entity-registration entity-id) ERR-RECORD-MISSING)
    (asserts! (is-eq (get blockchain-address entity-record) tx-sender) ERR-OWNERSHIP-VIOLATION)
    (asserts! (> (len updated-handle) u0) ERR-INPUT-INVALID)
    (asserts! (< (len updated-handle) u51) ERR-INPUT-INVALID)
    (asserts! (validate-tag-collection updated-classifications) ERR-INPUT-INVALID)

    ;; Full profile update execution
    (map-set nexanode-entity-registry
      { entity-id: entity-id }
      (merge entity-record { 
        display-handle: updated-handle, 
        description-content: updated-description, 
        classification-tags: updated-classifications 
      })
    )
    (ok true)
  )
)

;; Enhanced registration pathway for comprehensive onboarding
(define-public (register-nexanode-participant 
    (display-handle (string-ascii 50)) 
    (description-content (string-ascii 160)) 
    (classification-tags (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get registered-entity-count) u1))
    )
    ;; Complete parameter validation framework
    (asserts! (and (> (len display-handle) u0) (< (len display-handle) u51)) ERR-INPUT-INVALID)
    (asserts! (and (> (len description-content) u0) (< (len description-content) u161)) ERR-INPUT-INVALID)
    (asserts! (validate-tag-collection classification-tags) ERR-INPUT-INVALID)

    ;; Participant record establishment
    (map-insert nexanode-entity-registry
      { entity-id: new-participant-id }
      {
        display-handle: display-handle,
        blockchain-address: tx-sender,
        registration-block: block-height,
        description-content: description-content,
        classification-tags: classification-tags
      }
    )

    ;; Initial visibility configuration setup
    (map-insert visibility-control-framework
      { entity-id: new-participant-id, observer-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Participant counter maintenance
    (var-set registered-entity-count new-participant-id)
    (ok new-participant-id)
  )
)

;; Identity ownership verification protocol for authentication
(define-public (verify-identity-ownership (entity-id uint) (verification-principal principal))
  (let
    (
      (entity-record (unwrap! (map-get? nexanode-entity-registry { entity-id: entity-id }) ERR-RECORD-MISSING))
    )
    (ok (is-eq verification-principal (get blockchain-address entity-record)))
  )
)

