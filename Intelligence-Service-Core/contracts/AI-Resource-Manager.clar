;; Decentralized AI Model Marketplace Contract
;; A comprehensive marketplace for AI model access management with secure swapping,
;; fee distribution, and decentralized ownership. Users can register AI models,
;; purchase access rights, and seamlessly switch between different models
;; while maintaining transparent pricing and revenue sharing.

;;  CONTRACT CONFIGURATION 

;; Core contract settings
(define-constant contract-deployer tx-sender)
(define-constant maximum-fee-basis-points u1000) ;; 10% maximum platform fee
(define-constant minimum-model-cost u100000) ;; 0.1 STX minimum cost
(define-constant maximum-batch-operations u10)
(define-constant platform-fee-basis-points-default u250) ;; 2.5% default fee

;; Error constants - validation and authorization
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-MODEL-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-MODEL-ALREADY-EXISTS (err u104))
(define-constant ERR-IDENTICAL-MODEL-SWAP (err u105))
(define-constant ERR-CONTRACT-SUSPENDED (err u106))
(define-constant ERR-INVALID-MODEL-IDENTIFIER (err u107))
(define-constant ERR-MODEL-INACTIVE-STATUS (err u108))
(define-constant ERR-BATCH-LIMIT-EXCEEDED (err u109))
(define-constant ERR-INSUFFICIENT-BALANCE-FOR-WITHDRAWAL (err u110))
(define-constant ERR-MODEL-OWNER-ONLY (err u111))
(define-constant ERR-FEE-PERCENTAGE-TOO-HIGH (err u112))
(define-constant ERR-INVALID-INPUT-DATA (err u113))

;;  STATE MANAGEMENT 

;; Global contract state
(define-data-var marketplace-suspended bool false)
(define-data-var current-model-identifier uint u1)
(define-data-var platform-revenue-percentage uint platform-fee-basis-points-default)
(define-data-var total-platform-revenue uint u0)
(define-data-var total-transactions-processed uint u0)

;;  DATA STRUCTURES

;; AI Model registry with comprehensive metadata
(define-map ai-model-registry
  { model-identifier: uint }
  {
    model-name: (string-ascii 50),
    model-description: (string-ascii 200),
    access-cost-per-swap: uint,
    model-owner-principal: principal,
    is-currently-active: bool,
    total-swap-transactions: uint,
    creation-block-height: uint,
    last-updated-height: uint,
    revenue-earned: uint
  }
)

;; User financial balances within the marketplace
(define-map user-marketplace-balances
  { user-principal: principal }
  { 
    available-balance: uint,
    total-deposited: uint,
    total-spent: uint,
    last-transaction-height: uint
  }
)

;; Active model assignments for users
(define-map user-active-model-assignments
  { user-principal: principal }
  { 
    currently-assigned-model-id: uint,
    assignment-timestamp: uint,
    previous-model-id: (optional uint)
  }
)

;; Model access permissions and purchase history
(define-map user-model-access-permissions
  { user-principal: principal, model-identifier: uint }
  { 
    has-valid-access: bool,
    initial-purchase-height: uint,
    last-access-height: uint,
    total-swaps-to-model: uint
  }
)

;; Model performance and usage analytics
(define-map model-usage-analytics
  { model-identifier: uint }
  {
    unique-users-count: uint,
    total-revenue-generated: uint,
    average-daily-swaps: uint,
    last-swap-timestamp: uint
  }
)

;;  READ-ONLY INTERFACE 

(define-read-only (get-ai-model-details (model-identifier uint))
  (map-get? ai-model-registry { model-identifier: model-identifier })
)

(define-read-only (get-user-available-balance (user-principal principal))
  (default-to u0 
    (get available-balance 
      (map-get? user-marketplace-balances { user-principal: user-principal })))
)

(define-read-only (get-user-total-deposits (user-principal principal))
  (default-to u0 
    (get total-deposited 
      (map-get? user-marketplace-balances { user-principal: user-principal })))
)

(define-read-only (get-user-assigned-model (user-principal principal))
  (get currently-assigned-model-id 
    (map-get? user-active-model-assignments { user-principal: user-principal }))
)

(define-read-only (check-model-access-permission (user-principal principal) (model-identifier uint))
  (default-to false 
    (get has-valid-access 
      (map-get? user-model-access-permissions 
        { user-principal: user-principal, model-identifier: model-identifier })))
)

(define-read-only (get-current-platform-fee-percentage)
  (var-get platform-revenue-percentage)
)

(define-read-only (is-marketplace-currently-suspended)
  (var-get marketplace-suspended)
)

(define-read-only (get-next-available-model-id)
  (var-get current-model-identifier)
)

(define-read-only (calculate-platform-fee-amount (transaction-amount uint))
  (/ (* transaction-amount (var-get platform-revenue-percentage)) u10000)
)

(define-read-only (get-marketplace-statistics)
  {
    total-revenue: (var-get total-platform-revenue),
    total-transactions: (var-get total-transactions-processed),
    active-models: (- (var-get current-model-identifier) u1),
    is-suspended: (var-get marketplace-suspended)
  }
)

(define-read-only (get-model-analytics (model-identifier uint))
  (map-get? model-usage-analytics { model-identifier: model-identifier })
)

;;  UTILITY FUNCTIONS 

(define-private (is-contract-deployer-calling)
  (is-eq tx-sender contract-deployer)
)

(define-private (validate-model-exists-and-active (model-identifier uint))
  (match (map-get? ai-model-registry { model-identifier: model-identifier })
    model-data (get is-currently-active model-data)
    false
  )
)

(define-private (get-model-owner-principal (model-identifier uint))
  (get model-owner-principal 
    (unwrap-panic (map-get? ai-model-registry { model-identifier: model-identifier })))
)

(define-private (increment-transaction-counter)
  (var-set total-transactions-processed 
    (+ (var-get total-transactions-processed) u1))
)

(define-private (update-user-balance-record (user-principal principal) (new-available-balance uint) (spent-amount uint))
  (let
    (
      (existing-balance-data (default-to 
        { available-balance: u0, total-deposited: u0, total-spent: u0, last-transaction-height: u0 }
        (map-get? user-marketplace-balances { user-principal: user-principal })))
    )
    (map-set user-marketplace-balances
      { user-principal: user-principal }
      (merge existing-balance-data {
        available-balance: new-available-balance,
        total-spent: (+ (get total-spent existing-balance-data) spent-amount),
        last-transaction-height: stacks-block-height
      })
    )
  )
)

;; Input validation functions
(define-private (validate-string-input (input (string-ascii 50)))
  (and (> (len input) u0) (<= (len input) u50))
)

(define-private (validate-description-input (input (string-ascii 200)))
  (and (> (len input) u0) (<= (len input) u200))
)

(define-private (validate-model-identifier (model-id uint))
  (and (> model-id u0) (< model-id (var-get current-model-identifier)))
)

;;  ADMINISTRATIVE FUNCTIONS 

(define-public (suspend-marketplace-operations)
  (begin
    (asserts! (is-contract-deployer-calling) ERR-UNAUTHORIZED-ACCESS)
    (var-set marketplace-suspended true)
    (ok true)
  )
)

(define-public (resume-marketplace-operations)
  (begin
    (asserts! (is-contract-deployer-calling) ERR-UNAUTHORIZED-ACCESS)
    (var-set marketplace-suspended false)
    (ok true)
  )
)

(define-public (update-platform-fee-percentage (new-fee-percentage uint))
  (begin
    (asserts! (is-contract-deployer-calling) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (<= new-fee-percentage maximum-fee-basis-points) ERR-FEE-PERCENTAGE-TOO-HIGH)
    (var-set platform-revenue-percentage new-fee-percentage)
    (ok true)
  )
)

(define-public (withdraw-platform-revenue (withdrawal-amount uint))
  (let
    (
      (current-platform-revenue (var-get total-platform-revenue))
    )
    (asserts! (is-contract-deployer-calling) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (<= withdrawal-amount current-platform-revenue) ERR-INSUFFICIENT-FUNDS)
    
    (var-set total-platform-revenue (- current-platform-revenue withdrawal-amount))
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender contract-deployer)))
    (ok withdrawal-amount)
  )
)

;;  MODEL LIFECYCLE MANAGEMENT 

(define-public (register-new-ai-model 
    (model-name (string-ascii 50)) 
    (model-description (string-ascii 200)) 
    (access-cost-per-swap uint))
  (let
    (
      (new-model-identifier (var-get current-model-identifier))
      (validated-name model-name)
      (validated-description model-description)
    )
    (asserts! (not (var-get marketplace-suspended)) ERR-CONTRACT-SUSPENDED)
    (asserts! (>= access-cost-per-swap minimum-model-cost) ERR-INVALID-AMOUNT)
    (asserts! (validate-string-input model-name) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-description-input model-description) ERR-INVALID-INPUT-DATA)
    
    ;; Register the new AI model with validated inputs
    (map-set ai-model-registry
      { model-identifier: new-model-identifier }
      {
        model-name: validated-name,
        model-description: validated-description,
        access-cost-per-swap: access-cost-per-swap,
        model-owner-principal: tx-sender,
        is-currently-active: true,
        total-swap-transactions: u0,
        creation-block-height: stacks-block-height,
        last-updated-height: stacks-block-height,
        revenue-earned: u0
      }
    )
    
    ;; Initialize analytics for the model
    (map-set model-usage-analytics
      { model-identifier: new-model-identifier }
      {
        unique-users-count: u0,
        total-revenue-generated: u0,
        average-daily-swaps: u0,
        last-swap-timestamp: stacks-block-height
      }
    )
    
    (var-set current-model-identifier (+ new-model-identifier u1))
    (ok new-model-identifier)
  )
)

(define-public (update-existing-ai-model 
    (model-identifier uint) 
    (updated-model-name (string-ascii 50)) 
    (updated-model-description (string-ascii 200)) 
    (updated-access-cost uint) 
    (updated-active-status bool))
  (let
    (
      (validated-model-id model-identifier)
      (existing-model-data (unwrap! (map-get? ai-model-registry { model-identifier: validated-model-id }) ERR-MODEL-NOT-FOUND))
      (validated-name updated-model-name)
      (validated-description updated-model-description)
    )
    (asserts! (not (var-get marketplace-suspended)) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-model-identifier model-identifier) ERR-INVALID-MODEL-IDENTIFIER)
    (asserts! (is-eq tx-sender (get model-owner-principal existing-model-data)) ERR-MODEL-OWNER-ONLY)
    (asserts! (>= updated-access-cost minimum-model-cost) ERR-INVALID-AMOUNT)
    (asserts! (validate-string-input updated-model-name) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-description-input updated-model-description) ERR-INVALID-INPUT-DATA)
    
    (map-set ai-model-registry
      { model-identifier: validated-model-id }
      (merge existing-model-data {
        model-name: validated-name,
        model-description: validated-description,
        access-cost-per-swap: updated-access-cost,
        is-currently-active: updated-active-status,
        last-updated-height: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;;  USER FINANCIAL OPERATIONS 

(define-public (deposit-funds-to-marketplace (deposit-amount uint))
  (let
    (
      (current-user-balance (get-user-available-balance tx-sender))
      (existing-balance-record (default-to 
        { available-balance: u0, total-deposited: u0, total-spent: u0, last-transaction-height: u0 }
        (map-get? user-marketplace-balances { user-principal: tx-sender })))
      (new-available-balance (+ current-user-balance deposit-amount))
      (new-total-deposited (+ (get total-deposited existing-balance-record) deposit-amount))
    )
    (asserts! (not (var-get marketplace-suspended)) ERR-CONTRACT-SUSPENDED)
    (asserts! (> deposit-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer STX from user to contract
    (try! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)))
    
    ;; Update user balance record
    (map-set user-marketplace-balances
      { user-principal: tx-sender }
      (merge existing-balance-record {
        available-balance: new-available-balance,
        total-deposited: new-total-deposited,
        last-transaction-height: stacks-block-height
      })
    )
    
    (ok new-available-balance)
  )
)

(define-public (withdraw-funds-from-marketplace (withdrawal-amount uint))
  (let
    (
      (current-user-balance (get-user-available-balance tx-sender))
    )
    (asserts! (not (var-get marketplace-suspended)) ERR-CONTRACT-SUSPENDED)
    (asserts! (> withdrawal-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-user-balance withdrawal-amount) ERR-INSUFFICIENT-BALANCE-FOR-WITHDRAWAL)
    
    ;; Update user balance
    (update-user-balance-record tx-sender (- current-user-balance withdrawal-amount) u0)
    
    ;; Transfer STX from contract back to user
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender tx-sender)))
    
    (ok (- current-user-balance withdrawal-amount))
  )
)

;;  CORE MODEL SWAPPING FUNCTIONALITY 

(define-public (execute-model-swap (target-model-identifier uint))
  (let
    (
      (validated-model-id target-model-identifier)
      (target-model-data (unwrap! (map-get? ai-model-registry { model-identifier: validated-model-id }) ERR-MODEL-NOT-FOUND))
      (current-assigned-model (get-user-assigned-model tx-sender))
      (user-current-balance (get-user-available-balance tx-sender))
      (swap-transaction-cost (get access-cost-per-swap target-model-data))
      (calculated-platform-fee (calculate-platform-fee-amount swap-transaction-cost))
      (model-owner-payment (- swap-transaction-cost calculated-platform-fee))
      (target-model-owner (get model-owner-principal target-model-data))
    )
    (asserts! (not (var-get marketplace-suspended)) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-model-identifier target-model-identifier) ERR-INVALID-MODEL-IDENTIFIER)
    (asserts! (get is-currently-active target-model-data) ERR-MODEL-INACTIVE-STATUS)
    (asserts! (not (is-eq (some validated-model-id) current-assigned-model)) ERR-IDENTICAL-MODEL-SWAP)
    (asserts! (>= user-current-balance swap-transaction-cost) ERR-INSUFFICIENT-FUNDS)
    
    ;; Process payment and update balances
    (update-user-balance-record tx-sender (- user-current-balance swap-transaction-cost) swap-transaction-cost)
    
    ;; Update user's active model assignment
    (map-set user-active-model-assignments
      { user-principal: tx-sender }
      { 
        currently-assigned-model-id: validated-model-id,
        assignment-timestamp: stacks-block-height,
        previous-model-id: current-assigned-model
      }
    )
    
    ;; Grant or update model access permissions
    (let
      (
        (existing-access-data (default-to 
          { has-valid-access: false, initial-purchase-height: u0, last-access-height: u0, total-swaps-to-model: u0 }
          (map-get? user-model-access-permissions { user-principal: tx-sender, model-identifier: validated-model-id })))
      )
      (map-set user-model-access-permissions
        { user-principal: tx-sender, model-identifier: validated-model-id }
        (merge existing-access-data {
          has-valid-access: true,
          initial-purchase-height: (if (get has-valid-access existing-access-data) 
            (get initial-purchase-height existing-access-data) 
            stacks-block-height),
          last-access-height: stacks-block-height,
          total-swaps-to-model: (+ (get total-swaps-to-model existing-access-data) u1)
        })
      )
    )
    
    ;; Update model statistics and analytics
    (map-set ai-model-registry
      { model-identifier: validated-model-id }
      (merge target-model-data { 
        total-swap-transactions: (+ (get total-swap-transactions target-model-data) u1),
        revenue-earned: (+ (get revenue-earned target-model-data) model-owner-payment)
      })
    )
    
    ;; Update platform revenue
    (var-set total-platform-revenue (+ (var-get total-platform-revenue) calculated-platform-fee))
    
    ;; Process payment to model owner (if different from platform)
    (if (not (is-eq target-model-owner contract-deployer))
      (try! (as-contract (stx-transfer? model-owner-payment tx-sender target-model-owner)))
      true
    )
    
    ;; Increment transaction counter
    (increment-transaction-counter)
    
    (ok validated-model-id)
  )
)

(define-public (execute-batch-model-swaps (target-model-identifiers (list 10 uint)))
  (let
    (
      (batch-size (len target-model-identifiers))
    )
    (asserts! (not (var-get marketplace-suspended)) ERR-CONTRACT-SUSPENDED)
    (asserts! (<= batch-size maximum-batch-operations) ERR-BATCH-LIMIT-EXCEEDED)
    
    (ok (map execute-model-swap target-model-identifiers))
  )
)

;;  EMERGENCY AND RECOVERY FUNCTIONS 

(define-public (emergency-fund-recovery)
  (let
    (
      (user-emergency-balance (get-user-available-balance tx-sender))
    )
    (asserts! (var-get marketplace-suspended) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> user-emergency-balance u0) ERR-INSUFFICIENT-FUNDS)
    
    ;; Reset user balance to zero
    (update-user-balance-record tx-sender u0 u0)
    
    ;; Transfer all user funds back
    (try! (as-contract (stx-transfer? user-emergency-balance tx-sender tx-sender)))
    (ok user-emergency-balance)
  )
)

;;  CONTRACT INITIALIZATION 

(define-public (initialize-marketplace-with-default-models)
  (begin
    (asserts! (is-contract-deployer-calling) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Create foundational AI models
    (try! (register-new-ai-model "GPT-4 Advanced" "State-of-the-art language model for complex reasoning" u2000000))
    (try! (register-new-ai-model "Claude Sonnet" "Balanced AI model for general-purpose applications" u1500000))
    (try! (register-new-ai-model "Llama 3 Open" "Open-source large language model for developers" u1000000))
    
    (ok true)
  )
)