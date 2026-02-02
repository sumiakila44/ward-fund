;; WardFund - Transparent Local Aid Fund (no traits, no cross-contract calls)
;; Purpose: Track per-ward budget allocations and disbursement requests with clear lifecycle.
;; Note: This contract records bookkeeping only; it does not transfer tokens or STX.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and Error Codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-NOT-FOUND   u404)
(define-constant ERR-INACTIVE    u405)
(define-constant ERR-BAD-STATUS  u409)
(define-constant ERR-INSUFFICIENT u410)
(define-constant ERR-INVALID      u422)

;; Request status codes
(define-constant STATUS-PENDING  u0)
(define-constant STATUS-APPROVED u1)
(define-constant STATUS-EXECUTED u2)
(define-constant STATUS-CANCELLED u3)
(define-constant STATUS-REJECTED u4)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var contract-owner principal tx-sender)
(define-data-var next-ward-id   uint u0)      ;; monotonic counter (1-based IDs)
(define-data-var next-req-id    uint u0)      ;; monotonic counter (1-based IDs)
(define-data-var total-allocated uint u0)
(define-data-var total-spent     uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Wards registry
(define-map wards
  (tuple (ward-id uint))
  (tuple (name (string-utf8 64))
         (lead principal)
         (active bool)
         (created-at uint)))

;; Per-ward budget and activity counters
(define-map ward-stats
  (tuple (ward-id uint))
  (tuple (allocated uint)
         (spent uint)
         (approvals uint)
         (disbursements uint)))

;; Sum of amounts approved but not yet executed per ward
(define-map ward-pending-approved
  (tuple (ward-id uint))
  (tuple (sum uint)))

;; Requests by ID
(define-map requests
  (tuple (request-id uint))
  (tuple (ward-id uint)
         (to principal)
         (amount uint)
         (memo (string-utf8 96))
         (status uint)
         (created-by principal)
         (created-at uint)
         (approved-by (optional principal))
         (approved-at (optional uint))
         (executed-at (optional uint))))

;; Index requests by ward and position
(define-map ward-requests-index
  (tuple (ward-id uint) (idx uint))
  (tuple (request-id uint)))

;; Track number of requests per ward
(define-map ward-req-count
  (tuple (ward-id uint))
  (tuple (count uint)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (ensure-owner)
  (if (is-eq tx-sender (var-get contract-owner))
      (ok true)
      (err ERR-UNAUTHORIZED)))

(define-read-only (is-owner (who principal)) (is-eq who (var-get contract-owner)))


(define-read-only (get-ward (ward-id uint))
  (map-get? wards { ward-id: ward-id }))

(define-read-only (get-ward-stats (ward-id uint))
  (map-get? ward-stats { ward-id: ward-id }))

(define-read-only (get-ward-pending (ward-id uint))
  (map-get? ward-pending-approved { ward-id: ward-id }))

(define-read-only (get-request (request-id uint))
  (map-get? requests { request-id: request-id }))

(define-read-only (is-ward-active (ward-id uint))
  (match (map-get? wards { ward-id: ward-id })
    ward (get active ward)
    false))

(define-read-only (get-ward-lead (ward-id uint))
  (match (map-get? wards { ward-id: ward-id })
    ward (get lead ward)
    tx-sender))

(define-read-only (is-auth-for-ward (ward-id uint) (who principal))
  (let ((lead (get-ward-lead ward-id)))
    (or (is-eq who lead) (is-eq who (var-get contract-owner)))))

(define-private (ensure-ward-exists-and-active (ward-id uint))
  (match (map-get? wards { ward-id: ward-id })
    ward (if (get active ward)
             (ok true)
             (err ERR-INACTIVE))
    (err ERR-NOT-FOUND)))

(define-read-only (available-for-ward (ward-id uint))
  (let (
        (stats-opt (map-get? ward-stats { ward-id: ward-id }))
        (pend-opt  (map-get? ward-pending-approved { ward-id: ward-id }))
       )
    (match stats-opt stats
      (let (
            (alloc (get allocated stats))
            (spent (get spent stats))
            (pend  (match pend-opt p (get sum p) u0))
           )
        (if (> alloc (+ spent pend))
            (- alloc (+ spent pend))
            u0))
      u0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public: Ownership
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (transfer-ownership (new-owner principal))
  (if (is-eq tx-sender (var-get contract-owner))
      (begin (var-set contract-owner new-owner) (ok new-owner))
      (err ERR-UNAUTHORIZED)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public: Wards Management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (create-ward (name (string-utf8 64)) (lead principal))
  (begin
    (try! (ensure-owner))
    (let (
          (new-id (+ (var-get next-ward-id) u1))
          (ts (+ (var-get next-ward-id) u1))
         )
      (var-set next-ward-id new-id)
      (map-insert wards { ward-id: new-id }
        { name: name, lead: lead, active: true, created-at: ts })
      (map-insert ward-stats { ward-id: new-id }
        { allocated: u0, spent: u0, approvals: u0, disbursements: u0 })
      (ok new-id))))

(define-public (set-ward-active (ward-id uint) (active bool))
  (begin
    (try! (ensure-owner))
    (match (map-get? wards { ward-id: ward-id })
      ward
        (begin
          (map-set wards { ward-id: ward-id }
            { name: (get name ward), lead: (get lead ward), active: active, created-at: (get created-at ward) })
          (ok active))
      (err ERR-NOT-FOUND))))

(define-public (set-ward-lead (ward-id uint) (lead principal))
  (begin
    (try! (ensure-owner))
    (match (map-get? wards { ward-id: ward-id })
      ward
        (begin
          (map-set wards { ward-id: ward-id }
            { name: (get name ward), lead: lead, active: (get active ward), created-at: (get created-at ward) })
          (ok lead))
      (err ERR-NOT-FOUND))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public: Budget Management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (allocate-ward (ward-id uint) (amount uint))
  (begin
    (try! (ensure-owner))
    (try! (ensure-ward-exists-and-active ward-id))
    (if (> amount u0)
        (match (map-get? ward-stats { ward-id: ward-id })
          stats
            (let ((new-alloc (+ (get allocated stats) amount)))
              (map-set ward-stats { ward-id: ward-id }
                { allocated: new-alloc, spent: (get spent stats), approvals: (get approvals stats), disbursements: (get disbursements stats) })
              (var-set total-allocated (+ (var-get total-allocated) amount))
              (ok new-alloc))
          (err ERR-NOT-FOUND))
        (err ERR-INVALID))))

(define-public (revoke-allocation (ward-id uint) (amount uint))
  (begin
    (try! (ensure-owner))
    (try! (ensure-ward-exists-and-active ward-id))
    (if (> amount u0)
        (let ((pend (match (map-get? ward-pending-approved { ward-id: ward-id }) p (get sum p) u0)))
          (match (map-get? ward-stats { ward-id: ward-id })
            stats
              (let ((alloc (get allocated stats))
                    (spent (get spent stats)))
                (if (>= alloc amount)
                    (let ((post (- alloc amount)))
                      (if (>= post (+ spent pend))
                          (begin
                            (map-set ward-stats { ward-id: ward-id }
                              { allocated: post, spent: spent, approvals: (get approvals stats), disbursements: (get disbursements stats) })
                            (var-set total-allocated (- (var-get total-allocated) amount))
                            (ok post))
                          (err ERR-INSUFFICIENT)))
                    (err ERR-INSUFFICIENT)))
            (err ERR-NOT-FOUND)))
        (err ERR-INVALID))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public: Requests Lifecycle
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (submit-request (ward-id uint) (to principal) (amount uint) (memo (string-utf8 96)))
  (begin
    (try! (ensure-ward-exists-and-active ward-id))
    (if (is-auth-for-ward ward-id tx-sender)
        (if (> amount u0)
            (let ((req-id (+ (var-get next-req-id) u1))
                  (ts (+ (var-get next-req-id) u1)))
              (var-set next-req-id req-id)
              (map-insert requests { request-id: req-id }
                { ward-id: ward-id, to: to, amount: amount, memo: memo, status: STATUS-PENDING,
                  created-by: tx-sender, created-at: ts, approved-by: none, approved-at: none, executed-at: none })
              ;; index the request under ward
              (let ((curr-count (match (map-get? ward-req-count { ward-id: ward-id }) c (get count c) u0))
                    (next-idx (+ curr-count u1)))
                (map-set ward-req-count { ward-id: ward-id } { count: next-idx })
                (map-insert ward-requests-index { ward-id: ward-id, idx: curr-count } { request-id: req-id }))
              (ok req-id))
            (err ERR-INVALID))
        (err ERR-UNAUTHORIZED))))

(define-public (approve-request (request-id uint))
  (begin
    (try! (ensure-owner))
    (match (map-get? requests { request-id: request-id })
      req
        (let ((status (get status req))
              (ward-id (get ward-id req))
              (amt (get amount req)))
          (try! (ensure-ward-exists-and-active ward-id))
          (if (is-eq status STATUS-PENDING)
              (let ((avail (available-for-ward ward-id)))
                (if (>= avail amt)
                    (begin
                      (map-set requests { request-id: request-id }
                        { ward-id: ward-id, to: (get to req), amount: amt, memo: (get memo req),
                          status: STATUS-APPROVED, created-by: (get created-by req), created-at: (get created-at req),
                          approved-by: (some tx-sender), approved-at: (some request-id), executed-at: (get executed-at req) })
(match (map-get? ward-stats { ward-id: ward-id })
                        stats
                          (map-set ward-stats { ward-id: ward-id }
                            { allocated: (get allocated stats), spent: (get spent stats), approvals: (+ (get approvals stats) u1), disbursements: (get disbursements stats) })
                        false)
                      (let ((curr (match (map-get? ward-pending-approved { ward-id: ward-id }) p (get sum p) u0)))
                        (map-set ward-pending-approved { ward-id: ward-id } { sum: (+ curr amt) }))
                      (ok true))
                    (err ERR-INSUFFICIENT)))
              (err ERR-BAD-STATUS)))
      (err ERR-NOT-FOUND))))

(define-public (execute-request (request-id uint))
  (begin
    (match (map-get? requests { request-id: request-id })
      req
        (let ((status (get status req))
              (ward-id (get ward-id req))
              (amt (get amount req)))
          (try! (ensure-ward-exists-and-active ward-id))
          (if (or (is-eq tx-sender (var-get contract-owner)) (is-eq tx-sender (get-ward-lead ward-id)))
              (if (is-eq status STATUS-APPROVED)
                  (let ((avail (available-for-ward ward-id)))
                    (if (>= avail amt)
                        (begin
(match (map-get? ward-stats { ward-id: ward-id })
                            stats
                              (map-set ward-stats { ward-id: ward-id }
                                { allocated: (get allocated stats), spent: (+ (get spent stats) amt), approvals: (get approvals stats), disbursements: (+ (get disbursements stats) u1) })
                            false)
                          (let ((curr (match (map-get? ward-pending-approved { ward-id: ward-id }) p (get sum p) u0)))
                            (map-set ward-pending-approved { ward-id: ward-id } { sum: (if (>= curr amt) (- curr amt) u0) }))
                          (var-set total-spent (+ (var-get total-spent) amt))
                          (map-set requests { request-id: request-id }
                            { ward-id: ward-id, to: (get to req), amount: amt, memo: (get memo req),
                              status: STATUS-EXECUTED, created-by: (get created-by req), created-at: (get created-at req),
                              approved-by: (get approved-by req), approved-at: (get approved-at req), executed-at: (some request-id) })
                          (print { event: "disbursement", ward-id: ward-id, request-id: request-id, to: (get to req), amount: amt })
                          (ok true))
                        (err ERR-INSUFFICIENT)))
                  (err ERR-BAD-STATUS))
              (err ERR-UNAUTHORIZED)))
      (err ERR-NOT-FOUND))))

(define-public (cancel-request (request-id uint))
  (begin
    (match (map-get? requests { request-id: request-id })
      req
        (let ((status (get status req)))
          (if (is-eq status STATUS-PENDING)
              (if (is-eq tx-sender (get created-by req))
                  (begin
                    (map-set requests { request-id: request-id }
                      { ward-id: (get ward-id req), to: (get to req), amount: (get amount req), memo: (get memo req),
                        status: STATUS-CANCELLED, created-by: (get created-by req), created-at: (get created-at req),
                        approved-by: (get approved-by req), approved-at: (get approved-at req), executed-at: (get executed-at req) })
                    (ok true))
                  (err ERR-UNAUTHORIZED))
              (err ERR-BAD-STATUS)))
      (err ERR-NOT-FOUND))))

(define-public (reject-request (request-id uint))
  (begin
    (try! (ensure-owner))
    (match (map-get? requests { request-id: request-id })
      req
        (let ((status (get status req)))
          (if (is-eq status STATUS-PENDING)
              (begin
                (map-set requests { request-id: request-id }
                  { ward-id: (get ward-id req), to: (get to req), amount: (get amount req), memo: (get memo req),
                    status: STATUS-REJECTED, created-by: (get created-by req), created-at: (get created-at req),
                    approved-by: (get approved-by req), approved-at: (get approved-at req), executed-at: (get executed-at req) })
                (ok true))
              (err ERR-BAD-STATUS)))
      (err ERR-NOT-FOUND))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only Views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (ward-info (ward-id uint))
  (match (map-get? wards { ward-id: ward-id })
    w (some { ward-id: ward-id, name: (get name w), lead: (get lead w), active: (get active w), created-at: (get created-at w) })
    none))

(define-read-only (ward-stats-view (ward-id uint))
  (let (
        (stats (map-get? ward-stats { ward-id: ward-id }))
        (pend  (map-get? ward-pending-approved { ward-id: ward-id }))
       )
    (match stats s
      (some { ward-id: ward-id,
              allocated: (get allocated s),
              spent: (get spent s),
              approvals: (get approvals s),
              disbursements: (get disbursements s),
              pending-approved: (match pend p (get sum p) u0),
              available: (available-for-ward ward-id) })
      none)))

(define-read-only (request-view (request-id uint))
  (match (map-get? requests { request-id: request-id })
    r (some r)
    none))

(define-read-only (ward-request-count (ward-id uint))
  (match (map-get? ward-req-count { ward-id: ward-id })
    c (get count c)
    u0))

(define-read-only (ward-request-at (ward-id uint) (idx uint))
  (match (map-get? ward-requests-index { ward-id: ward-id, idx: idx })
    i (get request-id i)
    u0))

(define-read-only (summary)
  { total-wards: (var-get next-ward-id),
    total-requests: (var-get next-req-id),
    total-allocated: (var-get total-allocated),
    total-spent: (var-get total-spent) })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
