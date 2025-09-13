;; contractor-insurance.clar
;; Small Contractor Liability Insurance

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-STATE (err u103))
(define-constant ERR-NO-COVERAGE (err u104))
(define-constant ERR-CLAIM-NOT-OPEN (err u105))
(define-constant ERR-VALIDATION (err u106))

(define-data-var admin principal tx-sender)

(define-map contractors
  {contractor: principal}
  {name: (string-ascii 48), active: bool})

(define-map jobs
  {job-id: uint}
  {contractor: principal,
   description: (string-ascii 96),
   risk-score: uint,         ;; 0-100
   coverage-limit: uint,     ;; in micro-STX
   premium-rate: uint,       ;; basis points per job (1/100th of a percent)
   active: bool})

(define-map coverages
  {job-id: uint}
  {premium: uint, paid: bool, active: bool})

(define-map safety-events
  {job-id: uint, seq: uint}
  {timestamp: uint, severity: uint, note: (string-ascii 64)})

(define-map claims
  {claim-id: uint}
  {job-id: uint,
   claimant: principal,
   amount: uint,
   status: (string-ascii 16)}) ;; "open" | "approved" | "rejected" | "paid"

(define-data-var next-job-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-event-seq uint u1)

(define-read-only (get-admin) (ok (var-get admin)))

(define-private (is-admin (p principal))
  (is-eq p (var-get admin)))

(define-read-only (get-contractor (who principal))
  (match (map-get? contractors {contractor: who})
    contract (ok contract)
    (err u404)))

(define-read-only (get-job (job-id uint))
  (match (map-get? jobs {job-id: job-id})
    j (ok j)
    (err u404)))

(define-read-only (get-coverage (job-id uint))
  (match (map-get? coverages {job-id: job-id})
    c (ok c)
    (err u404)))

(define-read-only (get-claim (claim-id uint))
  (match (map-get? claims {claim-id: claim-id})
    c (ok c)
    (err u404)))

;; Admin actions
(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (ok (var-set admin new-admin))))

(define-public (register-contractor (who principal) (name (string-ascii 48)))
  (begin
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? contractors {contractor: who})
      c (err u102)
      (begin
        (map-set contractors {contractor: who} {name: name, active: true})
        (ok true)))))

(define-public (set-contractor-active (who principal) (active bool))
  (begin
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? contractors {contractor: who})
      c (begin
          (map-set contractors {contractor: who} {name: (get name c), active: active})
          (ok true))
      (err u101))))

;; Jobs and coverage
(define-public (create-job (contractor principal)
                           (description (string-ascii 96))
                           (risk-score uint)
                           (coverage-limit uint))
  (let ((jid (var-get next-job-id))
        (rate (calc-premium-rate risk-score))
        (contractor-data (map-get? contractors {contractor: contractor}))
       )
    (begin
      (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
      (asserts! (<= risk-score u100) ERR-VALIDATION)
      (asserts! (is-some contractor-data) ERR-NOT-FOUND)
      (asserts! (get active (unwrap-panic contractor-data)) ERR-INVALID-STATE)
      (map-set jobs {job-id: jid}
        {contractor: contractor,
         description: description,
         risk-score: risk-score,
         coverage-limit: coverage-limit,
         premium-rate: rate,
         active: true})
      (map-set coverages {job-id: jid}
        {premium: (calc-premium-amount coverage-limit rate), paid: false, active: true})
      (var-set next-job-id (+ jid u1))
      (ok jid))))

(define-read-only (calc-premium-rate (risk-score uint))
  (let (
        ;; Example tiering: base 1% (100 bps) + risk-score * 10 bps, capped at 10%
        (base u100)
        (per-point u10)
        (calculated (+ base (* risk-score per-point)))
        (bps (if (> calculated u1000) u1000 calculated))
       )
    bps))

(define-read-only (calc-premium-amount (coverage-limit uint) (premium-rate-bps uint))
  (/ (* coverage-limit premium-rate-bps) u10000))

(define-public (pay-premium (job-id uint))
  (begin
    (match (map-get? coverages {job-id: job-id})
      c
      (begin
        (asserts! (get active c) ERR-INVALID-STATE)
        (asserts! (not (get paid c)) ERR-INVALID-STATE)
        ;; In a full implementation, transfer of premium in STX/token would occur here.
        (map-set coverages {job-id: job-id}
          {premium: (get premium c), paid: true, active: true})
        (ok true))
      (err u101))))

;; Safety monitoring
(define-public (record-safety-event (job-id uint) (severity uint) (note (string-ascii 64)))
  (let ((jid job-id)
        (seq (var-get next-event-seq))
        (job-data (map-get? jobs {job-id: jid})))
    (begin
      (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
      (asserts! (<= severity u100) ERR-VALIDATION)
      (asserts! (is-some job-data) ERR-NOT-FOUND)
      (asserts! (get active (unwrap-panic job-data)) ERR-INVALID-STATE)
      (map-set safety-events {job-id: jid, seq: seq}
        {timestamp: stacks-block-height, severity: severity, note: note})
      (var-set next-event-seq (+ seq u1))
      (ok seq))))

(define-read-only (estimate-risk-adjustment (job-id uint))
  (let ((latest (var-get next-event-seq)))
    ;; Simplified: if there are >= 3 events with severity > 70, add 200 bps, else 0 bps
    (if (>= (count-high-severity job-id u70) u3)
      u200
      u0)))

(define-read-only (count-high-severity (job-id uint) (threshold uint))
  ;; Simplified count - in a full implementation, this would iterate through events
  ;; For now, return a placeholder value
  u0)

;; Claims lifecycle
(define-public (open-claim (job-id uint) (amount uint))
  (let ((cid (var-get next-claim-id))
        (job-data (map-get? jobs {job-id: job-id}))
        (coverage-data (map-get? coverages {job-id: job-id})))
    (begin
      (asserts! (is-some job-data) ERR-NOT-FOUND)
      (asserts! (is-some coverage-data) ERR-NOT-FOUND)
      (let ((j (unwrap-panic job-data))
            (c (unwrap-panic coverage-data)))
        (begin
          (asserts! (get active j) ERR-INVALID-STATE)
          (asserts! (get active c) ERR-INVALID-STATE)
          (asserts! (get paid c) ERR-NO-COVERAGE)
          (asserts! (<= amount (get coverage-limit j)) ERR-VALIDATION)
          (map-set claims {claim-id: cid}
            {job-id: job-id, claimant: tx-sender, amount: amount, status: "open"})
          (var-set next-claim-id (+ cid u1))
          (ok cid))))))

(define-public (review-claim (claim-id uint) (approve bool))
  (begin
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? claims {claim-id: claim-id})
      c (begin
          (asserts! (is-eq (get status c) "open") ERR-CLAIM-NOT-OPEN)
          (map-set claims {claim-id: claim-id}
            {job-id: (get job-id c), claimant: (get claimant c), amount: (get amount c), status: (if approve "approved" "rejected")})
          (ok approve))
      (err u101))))

(define-public (payout-claim (claim-id uint))
  (begin
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? claims {claim-id: claim-id})
      c (begin
          (asserts! (is-eq (get status c) "approved") ERR-INVALID-STATE)
          ;; In a full implementation, a token/STX transfer to claimant would occur here.
          (map-set claims {claim-id: claim-id}
            {job-id: (get job-id c), claimant: (get claimant c), amount: (get amount c), status: "paid"})
          (ok true))
      (err u101))))

;; Utilities
(define-read-only (is-job-covered (job-id uint))
  (match (map-get? coverages {job-id: job-id})
    c (ok (and (get active c) (get paid c)))
    (err u101)))


;; title: contractor-insurance
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

