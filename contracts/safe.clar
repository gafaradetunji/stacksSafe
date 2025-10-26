(use-trait stack-trait 'SP000000000000000000002Q6VF78.stack-stx-trait.stack-stx-trait)

;;  SAVINGS + STACKING CONTRACT
;;    A decentralized savings platform where:
;;      - Users create miltiple savings plans.
;;      - When total stacking >= threshold, stacking auto-starts.
;;      - Withdrawals apply penalties if early.

;;CONSTANTS
(define-constant MAX-SAVINGS-PER-USER u10)
(define-constant MIN-STACKING-THRESHOLD u90000)
(define-constant PENALTY-PERCENT u5)
(define-constant ERR-MAX-SAVINGS (err u100))
(define-constant ERR-INVALID-PLAN (err u101))
(define-constant ERR-NOT-OWNER (err u102))
(define-constant ERR-ALREADY-STACKED (err u103))
(define-constant ERR-NOT-LOCKED (err u104))
(define-constant ERR-NOT-EXPIRED (err u105))
(define-constant ERR-BELOW-THRESHOLD (err u106))
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var plan-counter uint u0)
(define-data-var total-stacking-locked uint u0)
(define-data-var stacking-active bool false)

(define-map savings-plans
  ((plan-id uint))
  (
    (owner principal)
    (balance uint)
    (lock-start uint)
    (lock-duration uint)
    (is-stacking bool)
    (is-locked bool)
    (is-withdrawn bool)
  )
)

(define-map user-plans
  ((user principal))
  (
    (plans (list 10 uint))
  )
)

;;READ FUNCTIONS

(define-read-only (get-user-plans (user principal))
  (default-to (list) (get plans (map-get? user-plans {user: user})))
)

(define-read-only (get-plan (plan-id uint))
  (map-get? savings-plans {plan-id: plan-id})
)

(define-read-only (get-total-stacking-locked)
  (var-get total-stacking-locked)
)

(define-read-only (is-stacking-active)
  (var-get stacking-active)
)

;; private functions

(define-private (auto-initiate-stacking)
  (let ((total (var-get total-stacking-locked)))
    (if (and (not (var-get stacking-active)) (>= total MIN-STACKING-THRESHOLD))
        (begin
          (let
            (
              (pox-address (tuple
                (version 0x01)
                (hashbytes 0x8f4c2d91b0e732d8c4a23475a09f2a1df4b5a6d32c94aeb6cb4bb9e51b894a23)
              ))
              (burn-height (unwrap-panic (get-burn-block-info? burn-block-height)))
              (lock-period u3)
            )
            (let
              ((stack-result (contract-call? 'SP000000000000000000002Q6VF78.stack-stx-trait stack-stx total pox-address (+ burn-height u5) lock-period)))
              (match stack-result
                ok-data
                (begin
                  (var-set stacking-active true)
                  (ok {status: "Stacking initiated", total-locked: total, details: ok-data})
                )
                err-data
                (err err-data)
              )
            )
          )
        )
        (ok false)
    )
  )
)

;;PUBLIC FUNCTIONS

;; Creates a savings plan
(define-public (create-savings-plan (lock-duration uint))
  (let
    (
      (user tx-sender)
      (user-data (map-get? user-plans {user: user}))
      (current-plans (default-to (list) (get plans user-data)))
      (plan-count (len current-plans))
    )
    (if (>= plan-count MAX-SAVINGS-PER-USER)
        ERR-MAX-SAVINGS
        (let
          (
            (new-id (+ u1 (var-get plan-counter)))
            (new-list (append current-plans new-id))
          )
          (begin
            (map-set savings-plans
              {plan-id: new-id}
              {
                owner: user,
                balance: u0,
                lock-start: block-height,
                lock-duration: lock-duration,
                is-stacking: false,
                is-locked: true,
                is-withdrawn: false
              })
            (map-set user-plans {user: user} {plans: new-list})
            (var-set plan-counter new-id)
            (ok new-id)
          )
        )
    )
  )
)

;; Deposit into a plan
(define-public (deposit (plan-id uint))
  (let ((plan (map-get? savings-plans {plan-id: plan-id})))
    (match plan
      plan-data
      (begin
        (asserts! (is-eq (get owner plan-data) tx-sender) ERR-NOT-OWNER)
        (let ((amount (stx-get-transfer-amount)))
          (map-set savings-plans
            {plan-id: plan-id}
            (merge plan-data {balance: (+ (get balance plan-data) amount)})
          )
          (var-set total-stacking-locked (+ (var-get total-stacking-locked) amount))
          (auto-initiate-stacking)
          (ok true)
        )
      )
      ERR-INVALID-PLAN
    )
  )
)

;; Withdraw from plan
(define-public (withdraw (plan-id uint))
  (let ((plan (map-get? savings-plans {plan-id: plan-id})))
    (match plan
      plan-data
      (begin
        (asserts! (is-eq (get owner plan-data) tx-sender) ERR-NOT-OWNER)
        (let
          (
            (start (get lock-start plan-data))
            (duration (get lock-duration plan-data))
            (amount (get balance plan-data))
          )
          (if (>= block-height (+ start duration))
              ;; Withdraw without penalty
              (begin
                (stx-transfer? amount tx-sender)
                (map-set savings-plans
                  {plan-id: plan-id}
                  (merge plan-data {balance: u0, is-withdrawn: true, is-locked: false})
                )
                (ok amount)
              )
              ;; Early withdrawal 5% penalty
              (let
                (
                  (penalty (/ (* amount PENALTY-PERCENT) u100))
                  (after-penalty (- amount penalty))
                )
                (begin
                  (stx-transfer? after-penalty tx-sender)
                  (stx-transfer? penalty CONTRACT-OWNER)
                  (map-set savings-plans
                    {plan-id: plan-id}
                    (merge plan-data {balance: u0, is-withdrawn: true, is-locked: false})
                  )
                  (ok after-penalty)
                )
              )
          )
        )
      )
      ERR-INVALID-PLAN
    )
  )
)
