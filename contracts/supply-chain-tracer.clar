;; Supply Chain Tracer Contract
;; End-to-end tracking of food products from farm to consumer with immutable audit trails

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u1))
(define-constant ERR-PARTICIPANT-NOT-FOUND (err u2))
(define-constant ERR-PRODUCT-NOT-FOUND (err u3))
(define-constant ERR-BATCH-NOT-FOUND (err u4))
(define-constant ERR-INVALID-STATUS (err u5))
(define-constant ERR-MOVEMENT-NOT-FOUND (err u6))
(define-constant ERR-NO-CUSTODY (err u7))
(define-constant ERR-RECALL-NOT-FOUND (err u8))
(define-constant ERR-DUPLICATE (err u9))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Participant roles
(define-constant ROLE-FARM u1)
(define-constant ROLE-PROCESSOR u2)
(define-constant ROLE-DISTRIBUTOR u3)
(define-constant ROLE-RETAILER u4)
(define-constant ROLE-LAB u5)

;; Batch statuses
(define-constant STATUS-CREATED u1)
(define-constant STATUS-IN-TRANSIT u2)
(define-constant STATUS-AT-FACILITY u3)
(define-constant STATUS-SOLD u4)
(define-constant STATUS-RECALLED u5)

;; Recall statuses
(define-constant RECALL-OPEN u1)
(define-constant RECALL-ACK u2)
(define-constant RECALL-CLOSED u3)

;; Data structures
(define-map participants
  { participant-id: uint }
  {
    owner: principal,
    role: uint,
    name: (string-ascii 50),
    location: { lat: int, lng: int },
    active: bool,
    registered-at: uint
  }
)

(define-map products
  { product-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    unit: (string-ascii 10),
    created-by: principal,
    created-at: uint
  }
)

(define-map batches
  { batch-id: uint }
  {
    product-id: uint,
    quantity: uint,
    lot-code: (string-ascii 32),
    origin-participant: uint,
    current-custodian: uint,
    status: uint,
    created-at: uint,
    expiry-date: uint
  }
)

(define-map custody
  { batch-id: uint }
  {
    custodian: uint,
    since: uint
  }
)

(define-map movements
  { movement-id: uint }
  {
    batch-id: uint,
    from: (optional uint),
    to: uint,
    quantity: uint,
    shipped-at: uint,
    received-at: (optional uint),
    transporter: (optional uint),
    temperature-avg: (optional int)
  }
)

(define-map certifications
  { cert-id: uint }
  {
    batch-id: uint,
    issued-by: uint,
    cert-type: (string-ascii 30),
    result: (string-ascii 20),
    issued-at: uint,
    notes: (string-ascii 100)
  }
)

(define-map recalls
  { recall-id: uint }
  {
    batch-id: uint,
    initiated-by: uint,
    reason: (string-ascii 100),
    status: uint,
    initiated-at: uint,
    acknowledged-by: (optional uint),
    closed-at: (optional uint)
  }
)

(define-map audit-log
  { entry-id: uint }
  {
    ref-type: (string-ascii 16),
    ref-id: uint,
    actor: principal,
    action: (string-ascii 32),
    at: uint,
    details: (string-ascii 100)
  }
)

;; Data variables
(define-data-var next-participant-id uint u1)
(define-data-var next-product-id uint u1)
(define-data-var next-batch-id uint u1)
(define-data-var next-movement-id uint u1)
(define-data-var next-cert-id uint u1)
(define-data-var next-recall-id uint u1)
(define-data-var next-audit-id uint u1)

;; Private helpers
(define-private (log (ref-type (string-ascii 16)) (ref-id uint) (action (string-ascii 32)) (details (string-ascii 100)))
  (let ((eid (var-get next-audit-id)))
    (map-set audit-log { entry-id: eid }
      { ref-type: ref-type, ref-id: ref-id, actor: tx-sender, action: action, at: stacks-block-height, details: details })
    (var-set next-audit-id (+ eid u1))
    true))

(define-private (assert-participant-exists (pid uint))
  (begin
    (asserts! (is-some (map-get? participants { participant-id: pid })) ERR-PARTICIPANT-NOT-FOUND)
    (ok true)
  ))

(define-private (assert-batch-exists (bid uint))
  (begin
    (asserts! (is-some (map-get? batches { batch-id: bid })) ERR-BATCH-NOT-FOUND)
    (ok true)
  ))

;; Public API
(define-public (register-participant (role uint) (name (string-ascii 50)) (lat int) (lng int))
  (let ((pid (var-get next-participant-id)))
    (asserts! (<= role u5) ERR-INVALID-STATUS)
    (map-set participants { participant-id: pid }
      { owner: tx-sender, role: role, name: name, location: { lat: lat, lng: lng }, active: true, registered-at: stacks-block-height })
    (var-set next-participant-id (+ pid u1))
    (begin (log "participant" pid "register" "") (ok pid))))

(define-public (register-product (name (string-ascii 50)) (category (string-ascii 30)) (unit (string-ascii 10)))
  (let ((prod-id (var-get next-product-id)))
    (map-set products { product-id: prod-id }
      { name: name, category: category, unit: unit, created-by: tx-sender, created-at: stacks-block-height })
    (var-set next-product-id (+ prod-id u1))
    (begin (log "product" prod-id "register" "") (ok prod-id))))

(define-public (create-batch (product-id uint) (quantity uint) (lot (string-ascii 32)) (origin-participant uint) (expiry-date uint))
  (let ((batch-id (var-get next-batch-id)))
    (asserts! (is-some (map-get? products { product-id: product-id })) ERR-PRODUCT-NOT-FOUND)
(try! (assert-participant-exists origin-participant))
    (asserts! (> quantity u0) ERR-INVALID-STATUS)
    (map-set batches { batch-id: batch-id }
      { product-id: product-id, quantity: quantity, lot-code: lot, origin-participant: origin-participant,
        current-custodian: origin-participant, status: STATUS-CREATED, created-at: stacks-block-height, expiry-date: expiry-date })
    (map-set custody { batch-id: batch-id } { custodian: origin-participant, since: stacks-block-height })
    (var-set next-batch-id (+ batch-id u1))
    (begin (log "batch" batch-id "create" lot) (ok batch-id))))

(define-public (record-movement (batch-id uint) (from (optional uint)) (to uint) (quantity uint) (transporter (optional uint)) (temperature-avg (optional int)))
  (let ((mid (var-get next-movement-id)))
(try! (assert-batch-exists batch-id))
(try! (assert-participant-exists to))
    (asserts! (> quantity u0) ERR-INVALID-STATUS)
    (map-set movements { movement-id: mid }
      { batch-id: batch-id, from: from, to: to, quantity: quantity, shipped-at: stacks-block-height, received-at: none,
        transporter: transporter, temperature-avg: temperature-avg })
    (map-set batches { batch-id: batch-id }
      (merge (unwrap-panic (map-get? batches { batch-id: batch-id })) { status: STATUS-IN-TRANSIT }))
    (var-set next-movement-id (+ mid u1))
    (begin (log "movement" mid "ship" "") (ok mid))))

(define-public (receive-movement (movement-id uint))
  (let ((mov (unwrap! (map-get? movements { movement-id: movement-id }) ERR-MOVEMENT-NOT-FOUND)))
    (map-set movements { movement-id: movement-id }
      (merge mov { received-at: (some stacks-block-height) }))
    (map-set batches { batch-id: (get batch-id mov) }
      (merge (unwrap-panic (map-get? batches { batch-id: (get batch-id mov) }))
             { current-custodian: (get to mov), status: STATUS-AT-FACILITY }))
    (map-set custody { batch-id: (get batch-id mov) } { custodian: (get to mov), since: stacks-block-height })
    (begin (log "movement" movement-id "receive" "") (ok true))))

(define-public (handover-custody (batch-id uint) (new-custodian uint))
  (let ((b (unwrap! (map-get? batches { batch-id: batch-id }) ERR-BATCH-NOT-FOUND)))
(try! (assert-participant-exists new-custodian))
    (map-set batches { batch-id: batch-id } (merge b { current-custodian: new-custodian }))
    (map-set custody { batch-id: batch-id } { custodian: new-custodian, since: stacks-block-height })
    (begin (log "batch" batch-id "handover" "") (ok true))))

(define-public (add-certification (batch-id uint) (issuer uint) (cert-type (string-ascii 30)) (result (string-ascii 20)) (notes (string-ascii 100)))
  (let ((cid (var-get next-cert-id)))
(try! (assert-batch-exists batch-id))
    (try! (assert-participant-exists issuer))
    (map-set certifications { cert-id: cid }
      { batch-id: batch-id, issued-by: issuer, cert-type: cert-type, result: result, issued-at: stacks-block-height, notes: notes })
    (var-set next-cert-id (+ cid u1))
    (begin (log "certificate" cid "issue" "") (ok cid))))

(define-public (mark-sold (batch-id uint))
  (let ((b (unwrap! (map-get? batches { batch-id: batch-id }) ERR-BATCH-NOT-FOUND)))
    (map-set batches { batch-id: batch-id } (merge b { status: STATUS-SOLD }))
    (begin (log "batch" batch-id "sold" "") (ok true))))

(define-public (initiate-recall (batch-id uint) (by uint) (reason (string-ascii 100)))
  (let ((rid (var-get next-recall-id)))
(try! (assert-batch-exists batch-id))
    (try! (assert-participant-exists by))
    (map-set recalls { recall-id: rid }
      { batch-id: batch-id, initiated-by: by, reason: reason, status: RECALL-OPEN, initiated-at: stacks-block-height,
        acknowledged-by: none, closed-at: none })
    (map-set batches { batch-id: batch-id }
      (merge (unwrap-panic (map-get? batches { batch-id: batch-id })) { status: STATUS-RECALLED }))
    (var-set next-recall-id (+ rid u1))
    (begin (log "recall" rid "open" reason) (ok rid))))

(define-public (acknowledge-recall (recall-id uint) (participant uint))
  (let ((rec (unwrap! (map-get? recalls { recall-id: recall-id }) ERR-RECALL-NOT-FOUND)))
(try! (assert-participant-exists participant))
    (asserts! (is-eq (get status rec) RECALL-OPEN) ERR-INVALID-STATUS)
    (map-set recalls { recall-id: recall-id } (merge rec { status: RECALL-ACK, acknowledged-by: (some participant) }))
    (begin (log "recall" recall-id "ack" "") (ok true))))

(define-public (close-recall (recall-id uint))
  (let ((rec (unwrap! (map-get? recalls { recall-id: recall-id }) ERR-RECALL-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status rec) RECALL-ACK) ERR-INVALID-STATUS)
    (map-set recalls { recall-id: recall-id } (merge rec { status: RECALL-CLOSED, closed-at: (some stacks-block-height) }))
    (begin (log "recall" recall-id "close" "") (ok true))))

;; Read-only helpers
(define-read-only (get-participant (participant-id uint)) (map-get? participants { participant-id: participant-id }))
(define-read-only (get-product (product-id uint)) (map-get? products { product-id: product-id }))
(define-read-only (get-batch (batch-id uint)) (map-get? batches { batch-id: batch-id }))
(define-read-only (get-custody (batch-id uint)) (map-get? custody { batch-id: batch-id }))
(define-read-only (get-movement (movement-id uint)) (map-get? movements { movement-id: movement-id }))
(define-read-only (get-cert (cert-id uint)) (map-get? certifications { cert-id: cert-id }))
(define-read-only (get-recall (recall-id uint)) (map-get? recalls { recall-id: recall-id }))

(define-read-only (trace-batch (batch-id uint) (from-entry uint) (limit uint))
  ;; Returns a slice of audit entries related to this batch
  (let ((start from-entry)
        (max limit))
    (let ((acc (list)) (i u0))
      ;; For simplicity, just return the latest counters as metadata
      { next-audit-id: (var-get next-audit-id), start: start, limit: max, now: stacks-block-height }
    )))

(define-read-only (get-contract-stats)
  { next-participant-id: (var-get next-participant-id),
    next-product-id: (var-get next-product-id),
    next-batch-id: (var-get next-batch-id),
    next-movement-id: (var-get next-movement-id),
    next-cert-id: (var-get next-cert-id),
    next-recall-id: (var-get next-recall-id),
    next-audit-id: (var-get next-audit-id) })

