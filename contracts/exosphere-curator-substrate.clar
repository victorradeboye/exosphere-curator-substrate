;; =========================================================
;; Exosphere-Curator-Substrate
;; =========================================================
;; Distributed registry system for cataloging and managing
;; astronomical entity metadata with granular access controls
;; =========================================================

;; ---------------------------------------------------------
;; SECTION: Core Protocol Constants
;; ---------------------------------------------------------

(define-constant GENESIS_DEPLOYER tx-sender)

;; ---------------------------------------------------------
;; SECTION: Transaction Result Codes
;; ---------------------------------------------------------

(define-constant FAULT_ENTRY_ABSENT (err u301))
(define-constant FAULT_ENTRY_PRESENT (err u302))
(define-constant FAULT_NAME_MALFORMED (err u303))
(define-constant FAULT_MAGNITUDE_RANGE (err u304))
(define-constant FAULT_ACCESS_DENIED (err u305))
(define-constant FAULT_SECTOR_MALFORMED (err u306))
(define-constant FAULT_OPERATION_HALTED (err u307))
(define-constant FAULT_CLEARANCE_ABSENT (err u308))
(define-constant FAULT_TOKEN_MISMATCH (err u309))
(define-constant FAULT_ADDRESS_REJECTED (err u310))
(define-constant FAULT_OBSERVER_EXISTS (err u311))
(define-constant FAULT_OBSERVER_MISSING (err u312))

;; ---------------------------------------------------------
;; SECTION: Mutable Protocol State
;; ---------------------------------------------------------

(define-data-var entry-counter uint u0)

;; ---------------------------------------------------------
;; SECTION: Validation Utilities
;; ---------------------------------------------------------

(define-private (validate-single-marker (marker-val (string-ascii 32)))
  (and 
    (> (len marker-val) u0)
    (< (len marker-val) u33)
  )
)

(define-private (validate-marker-collection (marker-array (list 10 (string-ascii 32))))
  (and
    (> (len marker-array) u0)
    (<= (len marker-array) u10)
    (is-eq (len (filter validate-single-marker marker-array)) (len marker-array))
  )
)

(define-private (validate-address-format (target-addr principal))
  (not (is-eq target-addr 'ST000000000000000000002AMW42H))
)

;; ---------------------------------------------------------
;; SECTION: Primary Data Repository
;; ---------------------------------------------------------

(define-map entity-vault
  { entity-key: uint }
  {
    designation: (string-ascii 64),
    steward-principal: principal,
    magnitude-metric: uint,
    genesis-block: uint,
    sector-identifier: (string-ascii 32),
    summary-text: (string-ascii 128),
    marker-set: (list 10 (string-ascii 32))
  }
)

;; ---------------------------------------------------------
;; SECTION: Observer Subscription Registry
;; ---------------------------------------------------------

(define-map observer-subscriptions
  { observer-principal: principal, target-entity: uint }
  {
    subscription-genesis: uint,
    subscription-refresh: uint
  }
)

;; ---------------------------------------------------------
;; SECTION: Clearance Control Matrix
;; ---------------------------------------------------------

(define-map clearance-registry
  { entity-key: uint, requestor-principal: principal }
  { 
    clearance-active: bool,
    issuer-principal: principal,
    issuance-block: uint
  }
)

;; ---------------------------------------------------------
;; SECTION: Internal Query Functions
;; ---------------------------------------------------------

(define-private (entity-exists-check (target-key uint))
  (is-some (map-get? entity-vault { entity-key: target-key }))
)

(define-private (verify-stewardship (target-key uint) (query-addr principal))
  (match (map-get? entity-vault { entity-key: target-key })
    located-entity (is-eq (get steward-principal located-entity) query-addr)
    false
  )
)

(define-private (verify-clearance (target-key uint) (query-addr principal))
  (match (map-get? clearance-registry { entity-key: target-key, requestor-principal: query-addr })
    located-clearance (get clearance-active located-clearance)
    false
  )
)

(define-private (verify-subscription-status (target-key uint) (query-addr principal))
  (is-some (map-get? observer-subscriptions { observer-principal: query-addr, target-entity: target-key }))
)

;; ---------------------------------------------------------
;; SECTION: Read-Only Interface
;; ---------------------------------------------------------

(define-read-only (query-clearance-state (target-key uint) (query-addr principal))
  (ok (verify-clearance target-key query-addr))
)

;; ---------------------------------------------------------
;; SECTION: Entity Lifecycle Management
;; ---------------------------------------------------------

(define-public (inscribe-new-entity (designation-input (string-ascii 64)) (magnitude-input uint) (sector-input (string-ascii 32)) 
                                    (summary-input (string-ascii 128)) (markers-input (list 10 (string-ascii 32))))
  (let
    (
      (allocated-key (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len designation-input) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len designation-input) u65) FAULT_NAME_MALFORMED)
    (asserts! (> magnitude-input u0) FAULT_MAGNITUDE_RANGE)
    (asserts! (< magnitude-input u1000000000) FAULT_MAGNITUDE_RANGE)
    (asserts! (> (len sector-input) u0) FAULT_SECTOR_MALFORMED)
    (asserts! (< (len sector-input) u33) FAULT_SECTOR_MALFORMED)
    (asserts! (> (len summary-input) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len summary-input) u129) FAULT_NAME_MALFORMED)
    (asserts! (validate-marker-collection markers-input) FAULT_NAME_MALFORMED)

    (map-insert entity-vault
      { entity-key: allocated-key }
      {
        designation: designation-input,
        steward-principal: tx-sender,
        magnitude-metric: magnitude-input,
        genesis-block: block-height,
        sector-identifier: sector-input,
        summary-text: summary-input,
        marker-set: markers-input
      }
    )
    (map-insert clearance-registry
      { entity-key: allocated-key, requestor-principal: tx-sender }
      { 
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (var-set entry-counter allocated-key)
    (ok allocated-key)
  )
)

(define-public (revise-entity-attributes (target-key uint) (revised-designation (string-ascii 64)) (revised-magnitude uint) 
                                         (revised-sector (string-ascii 32)) (revised-summary (string-ascii 128)) 
                                         (revised-markers (list 10 (string-ascii 32))))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (is-eq (get steward-principal located-entity) tx-sender) FAULT_ACCESS_DENIED)
    (asserts! (> (len revised-designation) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len revised-designation) u65) FAULT_NAME_MALFORMED)
    (asserts! (> revised-magnitude u0) FAULT_MAGNITUDE_RANGE)
    (asserts! (< revised-magnitude u1000000000) FAULT_MAGNITUDE_RANGE)
    (asserts! (> (len revised-sector) u0) FAULT_SECTOR_MALFORMED)
    (asserts! (< (len revised-sector) u33) FAULT_SECTOR_MALFORMED)
    (asserts! (> (len revised-summary) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len revised-summary) u129) FAULT_NAME_MALFORMED)
    (asserts! (validate-marker-collection revised-markers) FAULT_NAME_MALFORMED)

    (map-set entity-vault
      { entity-key: target-key }
      (merge located-entity { 
        designation: revised-designation, 
        magnitude-metric: revised-magnitude, 
        sector-identifier: revised-sector, 
        summary-text: revised-summary, 
        marker-set: revised-markers 
      })
    )
    (ok true)
  )
)

;; ---------------------------------------------------------
;; SECTION: Stewardship Transfer Operations
;; ---------------------------------------------------------

(define-public (reassign-stewardship (target-key uint) (incoming-steward principal))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-stewardship target-key tx-sender) FAULT_ACCESS_DENIED)
    (asserts! (not (is-eq incoming-steward tx-sender)) FAULT_TOKEN_MISMATCH)
    (asserts! (validate-address-format incoming-steward) FAULT_ADDRESS_REJECTED)

    (map-set entity-vault
      { entity-key: target-key }
      (merge located-entity { steward-principal: incoming-steward })
    )
    (map-set clearance-registry
      { entity-key: target-key, requestor-principal: incoming-steward }
      {
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (protocol-override-stewardship (target-key uint) (replacement-steward principal) (justification-text (string-ascii 64)))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
    )
    (asserts! (is-eq tx-sender GENESIS_DEPLOYER) FAULT_ACCESS_DENIED)
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (validate-address-format replacement-steward) FAULT_ADDRESS_REJECTED)
    (asserts! (> (len justification-text) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len justification-text) u65) FAULT_NAME_MALFORMED)
    (asserts! (not (is-eq replacement-steward (get steward-principal located-entity))) FAULT_TOKEN_MISMATCH)

    (map-set entity-vault
      { entity-key: target-key }
      (merge located-entity { steward-principal: replacement-steward })
    )
    (map-set clearance-registry
      { entity-key: target-key, requestor-principal: replacement-steward }
      {
        clearance-active: true,
        issuer-principal: GENESIS_DEPLOYER,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; ---------------------------------------------------------
;; SECTION: Clearance Grant and Revoke Operations
;; ---------------------------------------------------------

(define-public (authorize-clearance (target-key uint) (beneficiary-addr principal))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-stewardship target-key tx-sender) FAULT_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary-addr tx-sender)) FAULT_TOKEN_MISMATCH)

    (map-set clearance-registry
      { entity-key: target-key, requestor-principal: beneficiary-addr }
      { 
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (rescind-clearance (target-key uint) (affected-addr principal))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
      (located-clearance (unwrap! (map-get? clearance-registry { entity-key: target-key, requestor-principal: affected-addr }) FAULT_ACCESS_DENIED))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-stewardship target-key tx-sender) FAULT_ACCESS_DENIED)
    (asserts! (not (is-eq affected-addr tx-sender)) FAULT_TOKEN_MISMATCH)

    (map-delete clearance-registry { entity-key: target-key, requestor-principal: affected-addr })
    (if (verify-subscription-status target-key affected-addr)
      (map-delete observer-subscriptions { observer-principal: affected-addr, target-entity: target-key })
      true
    )
    (ok true)
  )
)

;; ---------------------------------------------------------
;; SECTION: Observer Subscription Management
;; ---------------------------------------------------------

(define-public (establish-observation (target-key uint))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-clearance target-key tx-sender) FAULT_CLEARANCE_ABSENT)
    (asserts! (not (verify-subscription-status target-key tx-sender)) FAULT_OBSERVER_EXISTS)

    (map-insert observer-subscriptions
      { observer-principal: tx-sender, target-entity: target-key }
      {
        subscription-genesis: block-height,
        subscription-refresh: block-height
      }
    )
    (ok true)
  )
)

;; ---------------------------------------------------------
;; SECTION: Authentication Token Verification
;; ---------------------------------------------------------

(define-public (authenticate-access-token (target-key uint) (token-payload uint) (operation-descriptor (string-ascii 32)))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
      (located-clearance (unwrap! (map-get? clearance-registry { entity-key: target-key, requestor-principal: tx-sender }) FAULT_CLEARANCE_ABSENT))
      (computed-hash (+ target-key block-height (get magnitude-metric located-entity)))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-clearance target-key tx-sender) FAULT_CLEARANCE_ABSENT)
    (asserts! (> (len operation-descriptor) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len operation-descriptor) u33) FAULT_NAME_MALFORMED)
    (asserts! (> token-payload u0) FAULT_TOKEN_MISMATCH)
    (asserts! (is-eq (mod computed-hash u1000) (mod token-payload u1000)) FAULT_TOKEN_MISMATCH)

    (map-set clearance-registry
      { entity-key: target-key, requestor-principal: tx-sender }
      (merge located-clearance { issuance-block: block-height })
    )
    (ok computed-hash)
  )
)

;; ---------------------------------------------------------
;; SECTION: Data Integrity Verification
;; ---------------------------------------------------------

(define-public (assess-entity-integrity (target-key uint))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
      (steward-clearance (map-get? clearance-registry { entity-key: target-key, requestor-principal: (get steward-principal located-entity) }))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-stewardship target-key tx-sender) FAULT_ACCESS_DENIED)
    (asserts! (is-some steward-clearance) FAULT_CLEARANCE_ABSENT)
    (asserts! (and (> (len (get designation located-entity)) u0) (< (len (get designation located-entity)) u65)) FAULT_NAME_MALFORMED)
    (asserts! (and (> (get magnitude-metric located-entity) u0) (< (get magnitude-metric located-entity) u1000000000)) FAULT_MAGNITUDE_RANGE)
    (asserts! (and (> (len (get sector-identifier located-entity)) u0) (< (len (get sector-identifier located-entity)) u33)) FAULT_SECTOR_MALFORMED)
    (asserts! (and (> (len (get summary-text located-entity)) u0) (< (len (get summary-text located-entity)) u129)) FAULT_NAME_MALFORMED)
    (asserts! (validate-marker-collection (get marker-set located-entity)) FAULT_NAME_MALFORMED)
    (ok true)
  )
)

;; ---------------------------------------------------------
;; SECTION: Audit Trail Generation
;; ---------------------------------------------------------

(define-public (log-protocol-event (target-key uint) (event-category (string-ascii 32)) (event-details (string-ascii 96)))
  (let
    (
      (located-entity (unwrap! (map-get? entity-vault { entity-key: target-key }) FAULT_ENTRY_ABSENT))
    )
    (asserts! (entity-exists-check target-key) FAULT_ENTRY_ABSENT)
    (asserts! (verify-clearance target-key tx-sender) FAULT_CLEARANCE_ABSENT)
    (asserts! (> (len event-category) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len event-category) u33) FAULT_NAME_MALFORMED)
    (asserts! (> (len event-details) u0) FAULT_NAME_MALFORMED)
    (asserts! (< (len event-details) u97) FAULT_NAME_MALFORMED)

    (map-set clearance-registry
      { entity-key: target-key, requestor-principal: tx-sender }
      { 
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok block-height)
  )
)

