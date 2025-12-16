;; (use-trait stack-trait 'SP000000000000000000002Q6VF78.stack-stx-trait.stack-stx-trait)

;;  SAVINGS + STACKING CONTRACT
;;    A decentralized savings platform where:
;;      - Users create multiple savings plans.
;;      - When total stacking >= threshold, stacking auto-starts.
;;      - Withdrawals apply penalties if early.
;;      - Users can set savings goals and choose strict locking.
;;      - Group savings (Ajo) enabled.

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
(define-constant ERR-LOCKED-STRICT (err u107))
(define-constant ERR-INVALID-GROUP (err u108))
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var plan-counter uint u0)
(define-data-var group-counter uint u0)
(define-data-var total-stacking-locked uint u0)
(define-data-var stacking-active bool false)

(define-map savings-plans
  { plan-id: uint }
  {
    owner: principal,
    balance: uint,
    lock-start: uint,
    lock-duration: uint,
    target-amount: uint,
    allow-emergency: bool,
    is-stacking: bool,
    is-locked: bool,
    is-withdrawn: bool
  }
)

(define-map user-plans
  { user: principal }
  {
    plans: (list 20 uint)
  }
)

;; Group Savings Data Structures
(define-map groups
  { group-id: uint }
  {
    name: (string-ascii 50),
    owner: principal,
    total-balance: uint,
    members: (list 20 principal)
  }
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

(define-read-only (get-group (group-id uint))
  (map-get? groups {group-id: group-id})
)

;; APY Estimator (Mock Calculation)
(define-read-only (get-apy-estimate)
  (ok u600) ;; Returns 6.00% represented as basis points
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
              (burn-height burn-block-height)
              (lock-period u3)
            )
            ;; (let
            ;;   ((stack-result (contract-call? 'SP000000000000000000002Q6VF78.stack-stx-trait stack-stx total pox-address (+ burn-height u5) lock-period)))
            ;;   (match stack-result
            ;;     ok-data
            ;;     (begin
            ;;       (var-set stacking-active true)
            ;;       (print {status: "Stacking initiated", total-locked: total, details: ok-data})
            ;;       (ok true)
            ;;     )
            ;;     err-data
            ;;     (err err-data)
            ;;   )
            ;; )
            ;; MOCKED SUCCESS FOR TESTING
            (begin
                 (var-set stacking-active true)
                 (print {status: "Stacking initiated (MOCKED)", total-locked: total})
                 (ok true)
            )
          )
        )
        (ok false)
    )
  )
)

;;PUBLIC FUNCTIONS

;; Creates a savings plan
(define-public (create-savings-plan (lock-duration uint) (target-amount uint) (allow-emergency bool))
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
            (new-list (unwrap-panic (as-max-len? (append current-plans new-id) u20)))
          )
          (begin
            (map-set savings-plans
              {plan-id: new-id}
              {
                owner: user,
                balance: u0,
                lock-start: burn-block-height,
                lock-duration: lock-duration,
                target-amount: target-amount,
                allow-emergency: allow-emergency,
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
(define-public (deposit (plan-id uint) (amount uint))
  (let ((plan (unwrap! (map-get? savings-plans {plan-id: plan-id}) ERR-INVALID-PLAN)))
    (begin
      (asserts! (is-eq (get owner plan) tx-sender) ERR-NOT-OWNER)
      ;; Transfer STX from user to contract
      (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
      (map-set savings-plans
        {plan-id: plan-id}
        (merge plan {balance: (+ (get balance plan) amount)})
      )
      (var-set total-stacking-locked (+ (var-get total-stacking-locked) amount))
      (let ((ign (auto-initiate-stacking)))
         (ok true)
      )
    )
  )
)

;; Extend lock duration
(define-public (extend-lock (plan-id uint) (additional-duration uint))
  (let ((plan (map-get? savings-plans {plan-id: plan-id})))
    (match plan
      plan-data
      (begin
        (asserts! (is-eq (get owner plan-data) tx-sender) ERR-NOT-OWNER)
        (map-set savings-plans
          {plan-id: plan-id}
          (merge plan-data {lock-duration: (+ (get lock-duration plan-data) additional-duration)})
        )
        (ok true)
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
          (if (>= burn-block-height (+ start duration))
              ;; Withdraw without penalty/Strict check ignored if expired
              ;; Transfer from contract to user
              (begin
                (try! (as-contract (stx-transfer? amount tx-sender (get owner plan-data))))
                (map-set savings-plans
                  {plan-id: plan-id}
                  (merge plan-data {balance: u0, is-withdrawn: true, is-locked: false})
                )
                (ok amount)
              )
              ;; Early withdrawal logic
              (if (get allow-emergency plan-data)
                  ;; Early withdrawal allowed with 5% penalty
                  (let
                    (
                      (penalty (/ (* amount PENALTY-PERCENT) u100))
                      (after-penalty (- amount penalty))
                    )
                    (begin
                      ;; Transfer after-penalty to user, penalty stays or goes to owner?
                      ;; Contract has the funds.
                      ;; Transfer after-penalty to user.
                      ;; Penalty stays in contract or goes to CONTRACT-OWNER?
                      ;; Original code: (stx-transfer? penalty CONTRACT-OWNER)
                      (try! (as-contract (stx-transfer? after-penalty tx-sender (get owner plan-data))))
                      (try! (as-contract (stx-transfer? penalty tx-sender CONTRACT-OWNER)))
                      (map-set savings-plans
                        {plan-id: plan-id}
                        (merge plan-data {balance: u0, is-withdrawn: true, is-locked: false})
                      )
                      (ok after-penalty)
                    )
                  )
                  ;; Early withdrawal NOT allowed
                  ERR-LOCKED-STRICT
              )
          )
        )
      )
      ERR-INVALID-PLAN
    )
  )
)

;; Group Functions

(define-public (create-group (name (string-ascii 50)))
  (let
    (
      (new-id (+ u1 (var-get group-counter)))
      (user tx-sender)
    )
    (map-set groups
      {group-id: new-id}
      {
        name: name,
        owner: user,
        total-balance: u0,
        members: (list user)
      }
    )
    (var-set group-counter new-id)
    (ok new-id)
  )
)

(define-public (deposit-group (group-id uint) (amount uint))
  (let ((group (map-get? groups {group-id: group-id})))
    (match group
      group-data
      (begin
        ;; Transfer STX from user to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set groups
          {group-id: group-id}
          (merge group-data {total-balance: (+ (get total-balance group-data) amount)})
        )
        (ok true)
      )
      ERR-INVALID-GROUP
    )
  )
)
