;; ChronoPlasma - Decentralized Temporal Infrastructure Protocol
;; A scheduling layer for time-dependent smart contract operations

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-executed (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-too-early (err u104))
(define-constant err-too-late (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-invalid-timestamp (err u107))
(define-constant err-scheduler-slashed (err u108))

;; Minimum stake required to become a scheduler (in microSTX)
(define-constant min-scheduler-stake u1000000)

;; Execution window tolerance (in blocks)
(define-constant execution-window u10)

;; Data Variables
(define-data-var next-schedule-id uint u1)
(define-data-var protocol-fee-rate uint u100) ;; 1% = 100 basis points

;; Data Maps

;; Scheduler Registry
(define-map schedulers
    principal
    {
        stake: uint,
        reputation-score: uint,
        total-executions: uint,
        failed-executions: uint,
        is-active: bool,
        slashed: bool
    }
)

;; Scheduled Tasks
(define-map scheduled-tasks
    uint
    {
        creator: principal,
        scheduler: (optional principal),
        target-contract: principal,
        execution-payload: (buff 2048),
        target-block: uint,
        payment: uint,
        executed: bool,
        execution-block: (optional uint),
        priority-level: uint,
        fallback-enabled: bool,
        fallback-block: (optional uint)
    }
)

;; Time Slot Auctions
(define-map time-slot-bids
    {block-height: uint, priority: uint}
    {
        bidder: principal,
        bid-amount: uint,
        schedule-id: uint
    }
)

;; Execution Proofs
(define-map execution-ledger
    uint
    {
        executor: principal,
        execution-block: uint,
        success: bool,
        timestamp: uint
    }
)

;; Read-only functions

(define-read-only (get-scheduler-info (scheduler principal))
    (map-get? schedulers scheduler)
)

(define-read-only (get-scheduled-task (schedule-id uint))
    (map-get? scheduled-tasks schedule-id)
)

(define-read-only (get-execution-proof (schedule-id uint))
    (map-get? execution-ledger schedule-id)
)

(define-read-only (get-next-schedule-id)
    (var-get next-schedule-id)
)

(define-read-only (is-scheduler-active (scheduler principal))
    (match (map-get? schedulers scheduler)
        scheduler-data (and (get is-active scheduler-data) (not (get slashed scheduler-data)))
        false
    )
)

(define-read-only (calculate-reputation (scheduler principal))
    (match (map-get? schedulers scheduler)
        scheduler-data 
        (let
            (
                (total (get total-executions scheduler-data))
                (failed (get failed-executions scheduler-data))
            )
            (if (> total u0)
                (/ (* (- total failed) u10000) total)
                u10000
            )
        )
        u0
    )
)

;; Public functions

;; Register as a scheduler by staking tokens
(define-public (register-scheduler (stake-amount uint))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (>= stake-amount min-scheduler-stake) err-insufficient-stake)
        (try! (stx-transfer? stake-amount caller (as-contract tx-sender)))
        (map-set schedulers caller {
            stake: stake-amount,
            reputation-score: u10000,
            total-executions: u0,
            failed-executions: u0,
            is-active: true,
            slashed: false
        })
        (ok true)
    )
)

;; Add stake to existing scheduler account
(define-public (add-stake (additional-stake uint))
    (let
        (
            (caller tx-sender)
            (current-scheduler (unwrap! (map-get? schedulers caller) err-not-found))
        )
        (asserts! (get is-active current-scheduler) err-unauthorized)
        (try! (stx-transfer? additional-stake caller (as-contract tx-sender)))
        (map-set schedulers caller 
            (merge current-scheduler {
                stake: (+ (get stake current-scheduler) additional-stake)
            })
        )
        (ok true)
    )
)

;; Create a new scheduled task
(define-public (schedule-task 
    (target-contract principal)
    (execution-payload (buff 2048))
    (target-block uint)
    (payment uint)
    (priority-level uint)
    (fallback-enabled bool)
    (fallback-block (optional uint))
)
    (let
        (
            (schedule-id (var-get next-schedule-id))
            (caller tx-sender)
        )
        (asserts! (> target-block block-height) err-invalid-timestamp)
        (try! (stx-transfer? payment caller (as-contract tx-sender)))
        
        (map-set scheduled-tasks schedule-id {
            creator: caller,
            scheduler: none,
            target-contract: target-contract,
            execution-payload: execution-payload,
            target-block: target-block,
            payment: payment,
            executed: false,
            execution-block: none,
            priority-level: priority-level,
            fallback-enabled: fallback-enabled,
            fallback-block: fallback-block
        })
        
        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
    )
)

;; Claim a scheduled task as a scheduler
(define-public (claim-task (schedule-id uint))
    (let
        (
            (caller tx-sender)
            (task (unwrap! (map-get? scheduled-tasks schedule-id) err-not-found))
            (scheduler-info (unwrap! (map-get? schedulers caller) err-unauthorized))
        )
        (asserts! (is-none (get scheduler task)) err-already-executed)
        (asserts! (not (get executed task)) err-already-executed)
        (asserts! (get is-active scheduler-info) err-unauthorized)
        (asserts! (not (get slashed scheduler-info)) err-scheduler-slashed)
        
        (map-set scheduled-tasks schedule-id 
            (merge task {scheduler: (some caller)})
        )
        (ok true)
    )
)

;; Execute a scheduled task
(define-public (execute-task (schedule-id uint))
    (let
        (
            (caller tx-sender)
            (task (unwrap! (map-get? scheduled-tasks schedule-id) err-not-found))
            (scheduler-address (unwrap! (get scheduler task) err-unauthorized))
            (target-block (get target-block task))
        )
        (asserts! (is-eq caller scheduler-address) err-unauthorized)
        (asserts! (not (get executed task)) err-already-executed)
        (asserts! (>= block-height target-block) err-too-early)
        (asserts! (<= block-height (+ target-block execution-window)) err-too-late)
        
        ;; Mark task as executed
        (map-set scheduled-tasks schedule-id 
            (merge task {
                executed: true,
                execution-block: (some block-height)
            })
        )
        
        ;; Record execution proof
        (map-set execution-ledger schedule-id {
            executor: caller,
            execution-block: block-height,
            success: true,
            timestamp: burn-block-height
        })
        
        ;; Update scheduler stats
        (try! (update-scheduler-stats caller true))
        
        ;; Transfer payment to scheduler
        (let
            (
                (fee (/ (* (get payment task) (var-get protocol-fee-rate)) u10000))
                (scheduler-payment (- (get payment task) fee))
            )
            (try! (as-contract (stx-transfer? scheduler-payment tx-sender caller)))
        )
        
        (ok true)
    )
)

;; Report failed execution and slash scheduler
(define-public (report-failed-execution (schedule-id uint))
    (let
        (
            (task (unwrap! (map-get? scheduled-tasks schedule-id) err-not-found))
            (scheduler-address (unwrap! (get scheduler task) err-not-found))
            (target-block (get target-block task))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (get executed task)) err-already-executed)
        (asserts! (> block-height (+ target-block execution-window)) err-too-early)
        
        ;; Update scheduler stats with failure
        (try! (update-scheduler-stats scheduler-address false))
        
        ;; Slash scheduler stake
        (try! (slash-scheduler scheduler-address))
        
        ;; Refund payment to task creator
        (try! (as-contract (stx-transfer? (get payment task) tx-sender (get creator task))))
        
        (ok true)
    )
)

;; Private functions

(define-private (update-scheduler-stats (scheduler principal) (success bool))
    (let
        (
            (scheduler-info (unwrap! (map-get? schedulers scheduler) err-not-found))
        )
        (map-set schedulers scheduler 
            (merge scheduler-info {
                total-executions: (+ (get total-executions scheduler-info) u1),
                failed-executions: (if success 
                    (get failed-executions scheduler-info)
                    (+ (get failed-executions scheduler-info) u1)
                ),
                reputation-score: (calculate-reputation scheduler)
            })
        )
        (ok true)
    )
)

(define-private (slash-scheduler (scheduler principal))
    (let
        (
            (scheduler-info (unwrap! (map-get? schedulers scheduler) err-not-found))
            (slash-amount (/ (get stake scheduler-info) u10))
        )
        (map-set schedulers scheduler 
            (merge scheduler-info {
                stake: (- (get stake scheduler-info) slash-amount),
                slashed: true,
                is-active: false
            })
        )
        (ok true)
    )
)

;; Withdraw stake (only if not active and not slashed)
(define-public (withdraw-stake)
    (let
        (
            (caller tx-sender)
            (scheduler-info (unwrap! (map-get? schedulers caller) err-not-found))
        )
        (asserts! (not (get is-active scheduler-info)) err-unauthorized)
        (asserts! (not (get slashed scheduler-info)) err-scheduler-slashed)
        
        (let
            (
                (stake-amount (get stake scheduler-info))
            )
            (try! (as-contract (stx-transfer? stake-amount tx-sender caller)))
            (map-delete schedulers caller)
            (ok stake-amount)
        )
    )
)

;; Deactivate scheduler
(define-public (deactivate-scheduler)
    (let
        (
            (caller tx-sender)
            (scheduler-info (unwrap! (map-get? schedulers caller) err-not-found))
        )
        (map-set schedulers caller 
            (merge scheduler-info {is-active: false})
        )
        (ok true)
    )
)

;; Reactivate scheduler
(define-public (reactivate-scheduler)
    (let
        (
            (caller tx-sender)
            (scheduler-info (unwrap! (map-get? schedulers caller) err-not-found))
        )
        (asserts! (not (get slashed scheduler-info)) err-scheduler-slashed)
        (map-set schedulers caller 
            (merge scheduler-info {is-active: true})
        )
        (ok true)
    )
)

;; Admin function to update protocol fee
(define-public (set-protocol-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-timestamp) ;; Max 10%
        (var-set protocol-fee-rate new-fee)
        (ok true)
    )
)
