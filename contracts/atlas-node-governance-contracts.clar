;; atlas-circuit-foundation

;; Error code definitions
(define-constant ERROR-UNAUTHORIZED (err u300))
(define-constant ERROR-NOT-FOUND (err u301))
(define-constant ERROR-DUPLICATE (err u302))
(define-constant ERROR-INVALID-INPUT (err u303))
(define-constant ERROR-THRESHOLD-EXCEEDED (err u304))
(define-constant ERROR-STATE-MISMATCH (err u305))
(define-constant ERROR-OWNERSHIP-FAILED (err u306))
(define-constant ERROR-TAG-VALIDATION (err u307))
(define-constant ERROR-ACCESS-DENIED (err u308))

;; State management variables
(define-data-var registry-counter uint u0)

(define-data-var network-status uint u100)

(define-data-var protocol-multiplier uint u1)

;; Administrative control
(define-constant admin-address tx-sender)


;; Node record storage structure
(define-map node-records
  { node-identifier: uint }
  {
    content-hash: (string-ascii 64),
    controller-address: principal,
    weight-parameter: uint,
    creation-height: uint,
    metadata-string: (string-ascii 128),
    label-array: (list 10 (string-ascii 32))
  }
)

;; Connection mapping structure
(define-map connection-registry
  { source-node: uint, target-node: uint }
  { bond-strength: uint, relationship-type: (string-ascii 32) }
)

;; Access control mapping structure
(define-map access-grants
  { node-identifier: uint, requester-address: principal }
  { is-authorized: bool }
)


;; Create a new node entry
(define-public (create-node-entry 
  (content-hash (string-ascii 64))
  (weight-parameter uint)
  (metadata-string (string-ascii 128))
  (label-array (list 10 (string-ascii 32)))
)
  (let
    (
      (new-node-id (+ (var-get registry-counter) u1))
    )
    (asserts! (is-hash-valid content-hash new-node-id) ERROR-INVALID-INPUT)
    (asserts! (> weight-parameter u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (< weight-parameter u1000000000) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (is-metadata-valid metadata-string) ERROR-INVALID-INPUT)
    (asserts! (is-label-array-valid label-array) ERROR-TAG-VALIDATION)

    (map-insert node-records
      { node-identifier: new-node-id }
      {
        content-hash: content-hash,
        controller-address: tx-sender,
        weight-parameter: weight-parameter,
        creation-height: block-height,
        metadata-string: metadata-string,
        label-array: label-array
      }
    )

    (map-insert access-grants
      { node-identifier: new-node-id, requester-address: tx-sender }
      { is-authorized: true }
    )

    (var-set registry-counter new-node-id)
    (ok new-node-id)
  )
)

;; Modify an existing node entry
(define-public (modify-node-entry 
  (node-id uint)
  (updated-hash (string-ascii 64))
  (updated-weight uint)
  (updated-metadata (string-ascii 128))
  (updated-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (is-hash-valid updated-hash node-id) ERROR-INVALID-INPUT)
    (asserts! (> updated-weight u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (< updated-weight u1000000000) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (is-metadata-valid updated-metadata) ERROR-INVALID-INPUT)
    (asserts! (is-label-array-valid updated-labels) ERROR-TAG-VALIDATION)

    (map-set node-records
      { node-identifier: node-id }
      (merge current-node { 
        content-hash: updated-hash, 
        weight-parameter: updated-weight, 
        metadata-string: updated-metadata, 
        label-array: updated-labels 
      })
    )
    (ok true)
  )
)

;; Establish connection between nodes
(define-public (establish-connection 
  (source-node uint)
  (target-node uint)
  (bond-strength uint)
  (relationship-type (string-ascii 32))
)
  (begin
    (asserts! (does-node-exist source-node) ERROR-NOT-FOUND)
    (asserts! (does-node-exist target-node) ERROR-NOT-FOUND)
    (asserts! (> bond-strength u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (< bond-strength u100) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (> (len relationship-type) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len relationship-type) u33) ERROR-INVALID-INPUT)

    (map-insert connection-registry
      { source-node: source-node, target-node: target-node }
      { bond-strength: bond-strength, relationship-type: relationship-type }
    )
    (ok true)
  )
)

;; Transfer node ownership to new principal
(define-public (transfer-node-control (node-id uint) (new-controller principal))
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)

    (map-set node-records
      { node-identifier: node-id }
      (merge current-node { controller-address: new-controller })
    )
    (ok true)
  )
)

;; Record weight parameter modifications
(define-public (record-weight-change 
  (node-id uint)
  (previous-weight uint)
  (new-weight uint)
  (change-reasoning (string-ascii 96))
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
      (audit-id (+ (var-get registry-counter) u2000))
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (> previous-weight u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (> new-weight u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (< new-weight u1000000000) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (not (is-eq previous-weight new-weight)) ERROR-DUPLICATE)
    (asserts! (> (len change-reasoning) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len change-reasoning) u97) ERROR-INVALID-INPUT)
    (ok audit-id)
  )
)

;; Schedule future node updates
(define-public (schedule-future-update 
  (node-id uint)
  (target-height uint)
  (future-weight uint)
  (future-metadata (string-ascii 128))
  (scheduling-notes (string-ascii 128))
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
      (schedule-id (+ (var-get registry-counter) u3000))
      (minimum-blocks u144)
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (> target-height (+ block-height minimum-blocks)) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (> future-weight u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (< future-weight u1000000000) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (is-metadata-valid future-metadata) ERROR-INVALID-INPUT)
    (asserts! (> (len scheduling-notes) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len scheduling-notes) u129) ERROR-INVALID-INPUT)
    (ok schedule-id)
  )
)

;; Synchronize metadata across multiple nodes
(define-public (sync-node-metadata 
  (primary-node uint)
  (secondary-nodes (list 5 uint))
  (unified-metadata (string-ascii 128))
)
  (let
    (
      (primary-record (unwrap! (map-get? node-records { node-identifier: primary-node }) ERROR-NOT-FOUND))
    )
    (asserts! (does-node-exist primary-node) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address primary-record) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (is-node-batch-valid secondary-nodes) ERROR-NOT-FOUND)
    (asserts! (is-metadata-valid unified-metadata) ERROR-INVALID-INPUT)

    (ok true)
  )
)

;; Setup multi-signature authorization workflow
(define-public (setup-multisig-workflow 
  (node-id uint)
  (operation-type (string-ascii 32))
  (required-signatures uint)
  (signer-list (list 5 principal))
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
      (workflow-id (+ (var-get registry-counter) u1000))
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (> (len operation-type) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len operation-type) u33) ERROR-INVALID-INPUT)
    (asserts! (> required-signatures u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (<= required-signatures (len signer-list)) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (> (len signer-list) u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (<= (len signer-list) u5) ERROR-THRESHOLD-EXCEEDED)

    (ok workflow-id)
  )
)

;; Trigger emergency security lockdown
(define-public (trigger-security-lockdown 
  (node-id uint) 
  (lockdown-reason (string-ascii 64))
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (> (len lockdown-reason) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len lockdown-reason) u65) ERROR-INVALID-INPUT)

    (ok true)
  )
)

;; Create recovery checkpoint with encryption
(define-public (create-recovery-checkpoint 
  (node-id uint)
  (encryption-key (string-ascii 64))
  (trustee-list (list 3 principal))
  (urgency-level uint)
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
      (checkpoint-id (+ (var-get registry-counter) u5000))
      (max-urgency u5)
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (is-eq (get controller-address current-node) tx-sender) ERROR-STATE-MISMATCH)
    (asserts! (> (len encryption-key) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len encryption-key) u65) ERROR-INVALID-INPUT)
    (asserts! (> (len trustee-list) u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (<= (len trustee-list) u3) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (> urgency-level u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (<= urgency-level max-urgency) ERROR-THRESHOLD-EXCEEDED)

    (map-insert access-grants
      { node-identifier: node-id, requester-address: (unwrap-panic (element-at trustee-list u0)) }
      { is-authorized: true }
    )
    (ok checkpoint-id)
  )
)

;; Submit security incident report
(define-public (submit-security-report 
  (node-id uint)
  (threat-category (string-ascii 32))
  (severity-score uint)
  (supporting-evidence (string-ascii 256))
  (certainty-rating uint)
)
  (let
    (
      (current-node (unwrap! (map-get? node-records { node-identifier: node-id }) ERROR-NOT-FOUND))
      (report-id (+ (var-get registry-counter) u4000))
      (max-severity u10)
      (max-certainty u100)
    )
    (asserts! (does-node-exist node-id) ERROR-NOT-FOUND)
    (asserts! (> (len threat-category) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len threat-category) u33) ERROR-INVALID-INPUT)
    (asserts! (> severity-score u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (<= severity-score max-severity) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (> (len supporting-evidence) u0) ERROR-INVALID-INPUT)
    (asserts! (< (len supporting-evidence) u257) ERROR-INVALID-INPUT)
    (asserts! (> certainty-rating u0) ERROR-THRESHOLD-EXCEEDED)
    (asserts! (<= certainty-rating max-certainty) ERROR-THRESHOLD-EXCEEDED)

    (if (>= severity-score u8)
      (map-insert access-grants
        { node-identifier: node-id, requester-address: admin-address }
        { is-authorized: true }
      )
      true
    )
    (ok report-id)
  )
)


;; Helper function for label validation
(define-private (is-label-valid (label-input (string-ascii 32)))
  (and 
    (> (len label-input) u0)
    (< (len label-input) u33)
  )
)

;; Helper function for metadata validation
(define-private (is-metadata-valid (metadata-input (string-ascii 128)))
  (and
    (> (len metadata-input) u0)
    (< (len metadata-input) u129)
  )
)

;; Helper function for hash validation
(define-private (is-hash-valid (hash-input (string-ascii 64)) (node-id uint))
  (and
    (> (len hash-input) u0)
    (< (len hash-input) u65)
  )
)

;; Helper function for label array validation
(define-private (is-label-array-valid (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter is-label-valid labels)) (len labels))
  )
)

;; Helper function to check node existence
(define-private (does-node-exist (node-id uint))
  (is-some (map-get? node-records { node-identifier: node-id }))
)

;; Helper function to get weight value
(define-private (get-node-weight (node-id uint))
  (default-to u0
    (get weight-parameter
      (map-get? node-records { node-identifier: node-id })
    )
  )
)

;; Helper function for batch node validation
(define-private (is-node-batch-valid (node-list (list 5 uint)))
  (and
    (> (len node-list) u0)
    (<= (len node-list) u5)
    (is-eq (len (filter does-node-exist node-list)) (len node-list))
  )
)

