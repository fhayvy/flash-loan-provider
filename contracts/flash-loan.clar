;; Flash Loan Provider Contract
;; A decentralized flash loan protocol on Stacks blockchain

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-INSUFFICIENT-LIQUIDITY (err u101))
(define-constant ERR-LOAN-NOT-REPAID (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-CALLBACK-FAILED (err u104))
(define-constant ERR-REENTRANCY (err u105))
(define-constant ERR-INSUFFICIENT-SHARES (err u106))
(define-constant ERR-CONTRACT-PAUSED (err u107))
(define-constant ERR-SHARE-CALCULATION-ERROR (err u108))
(define-constant ERR-INSUFFICIENT-FEES (err u109))
(define-constant ERR-TRANSFER-FAILED (err u110))

;; Flash loan fee (0.05% = 5 basis points)
(define-constant FLASH-LOAN-FEE u5)
(define-constant BASIS-POINTS u10000)

;; Data Variables
(define-data-var total-liquidity uint u0)
(define-data-var total-fees-collected uint u0)
(define-data-var contract-paused bool false)
(define-data-var flash-loan-in-progress bool false)

;; Maps
(define-map liquidity-providers principal uint)
(define-map provider-shares principal uint)

;; Events
(define-data-var last-event-id uint u0)

;; Read-only functions
(define-read-only (get-liquidity-amount (provider principal))
  (default-to u0 (map-get? liquidity-providers provider))
)

(define-read-only (get-provider-shares (provider principal))
  (default-to u0 (map-get? provider-shares provider))
)

(define-read-only (get-total-liquidity)
  (var-get total-liquidity)
)

(define-read-only (get-total-fees-collected)
  (var-get total-fees-collected)
)

(define-read-only (calculate-flash-loan-fee (amount uint))
  (/ (* amount FLASH-LOAN-FEE) BASIS-POINTS)
)

(define-read-only (get-available-liquidity)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

;; Private functions
(define-private (mint-shares (provider principal) (amount uint))
  (let ((current-shares (get-provider-shares provider))
        (total-supply (var-get total-liquidity))
        (available-balance (get-available-liquidity)))
    (if (is-eq available-balance u0)
        ERR-INSUFFICIENT-LIQUIDITY
        (let ((new-shares (if (is-eq total-supply u0)
                            amount
                            (/ (* amount total-supply) available-balance))))
          (map-set provider-shares provider (+ current-shares new-shares))
          (ok new-shares))))
)

(define-private (burn-shares (provider principal) (shares uint))
  (let ((current-shares (get-provider-shares provider)))
    (if (>= current-shares shares)
        (begin
          (map-set provider-shares provider (- current-shares shares))
          (ok true))
        ERR-INSUFFICIENT-SHARES))
)

;; Public functions

;; Add liquidity to the pool
(define-public (add-liquidity (amount uint))
  (let ((current-liquidity (get-liquidity-amount tx-sender)))
    (if (var-get contract-paused)
        ERR-CONTRACT-PAUSED
        (begin
          (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
          (map-set liquidity-providers tx-sender (+ current-liquidity amount))
          (var-set total-liquidity (+ (var-get total-liquidity) amount))
          (try! (mint-shares tx-sender amount))
          (ok true))))
)

;; Remove liquidity from the pool
(define-public (remove-liquidity (shares uint))
  (let ((provider-shares-amount (get-provider-shares tx-sender))
        (total-shares (var-get total-liquidity))
        (withdrawal-amount (if (is-eq total-shares u0)
                             u0
                             (/ (* shares (get-available-liquidity)) total-shares))))
    (if (> shares provider-shares-amount)
        ERR-INSUFFICIENT-SHARES
        (begin
          (try! (burn-shares tx-sender shares))
          (try! (as-contract (stx-transfer? withdrawal-amount tx-sender tx-sender)))
          (let ((current-liquidity (get-liquidity-amount tx-sender)))
            (map-set liquidity-providers tx-sender (if (>= current-liquidity withdrawal-amount)
                                                      (- current-liquidity withdrawal-amount)
                                                      u0)))
          (var-set total-liquidity (if (>= (var-get total-liquidity) withdrawal-amount)
                                     (- (var-get total-liquidity) withdrawal-amount)
                                     u0))
          (ok withdrawal-amount))))
)

;; Execute flash loan
(define-public (flash-loan (amount uint) (recipient principal) (callback-contract principal))
  (let ((fee (calculate-flash-loan-fee amount))
        (available-liquidity (get-available-liquidity)))
    (if (or (var-get contract-paused) 
            (var-get flash-loan-in-progress)
            (is-eq amount u0)
            (> amount available-liquidity))
        (if (var-get contract-paused) 
            ERR-CONTRACT-PAUSED
            (if (var-get flash-loan-in-progress)
                ERR-REENTRANCY
                (if (is-eq amount u0)
                    ERR-INVALID-AMOUNT
                    ERR-INSUFFICIENT-LIQUIDITY)))
        (begin
          ;; Set reentrancy guard
          (var-set flash-loan-in-progress true)
          
          ;; Transfer loan amount to recipient
          (try! (as-contract (stx-transfer? amount tx-sender recipient)))
          
          ;; Call the callback function (in a real implementation, this would be a contract call)
          ;; For this example, we assume the callback is handled off-chain or by the recipient
          
          ;; Check if loan + fee is repaid
          (let ((balance-after (get-available-liquidity))
                (expected-balance (+ available-liquidity fee)))
            (if (< balance-after expected-balance)
                (begin
                  ;; Reset reentrancy guard on failure
                  (var-set flash-loan-in-progress false)
                  ERR-LOAN-NOT-REPAID)
                (begin
                  ;; Update fees collected
                  (var-set total-fees-collected (+ (var-get total-fees-collected) fee))
                  ;; Reset reentrancy guard
                  (var-set flash-loan-in-progress false)
                  ;; Increment event ID
                  (var-set last-event-id (+ (var-get last-event-id) u1))
                  (ok true)))))))
)

;; Repay flash loan (to be called by the borrower)
(define-public (repay-flash-loan (amount uint))
  (let ((fee (calculate-flash-loan-fee amount))
        (total-repayment (+ amount fee)))
    (stx-transfer? total-repayment tx-sender (as-contract tx-sender)))
)

;; Administrative functions

;; Pause/unpause contract (owner only)
(define-public (set-contract-paused (paused bool))
  (if (is-eq tx-sender CONTRACT-OWNER)
      (begin
        (var-set contract-paused paused)
        (ok true))
      ERR-OWNER-ONLY)
)

;; Withdraw collected fees (owner only)
(define-public (withdraw-fees (amount uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
      (let ((available-fees (var-get total-fees-collected)))
        (if (> amount available-fees)
            ERR-INSUFFICIENT-FEES
            (begin
              (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
              (var-set total-fees-collected (- available-fees amount))
              (ok true))))
      ERR-OWNER-ONLY)
)

;; Emergency withdrawal (owner only)
(define-public (emergency-withdrawal (amount uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
      (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER))
      ERR-OWNER-ONLY)
)