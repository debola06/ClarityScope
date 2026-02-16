;; ClarityScope - Analytics Tracking Contract
;; A decentralized analytics platform for Stacks smart contracts

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-invalid-metric (err u103))

;; Data Variables
(define-data-var platform-fee uint u0)

;; Data Maps
;; Track registered contracts
(define-map registered-contracts
    principal
    {
        name: (string-ascii 64),
        registered-at: uint,
        total-events: uint,
        is-active: bool
    }
)

;; Track events for each contract
(define-map contract-events
    { contract: principal, event-id: uint }
    {
        event-name: (string-ascii 64),
        timestamp: uint,
        block-height: uint,
        data: (string-ascii 256)
    }
)

;; Track metrics per contract
(define-map contract-metrics
    principal
    {
        total-transactions: uint,
        unique-users: uint,
        last-activity: uint
    }
)

;; Track user interactions
(define-map user-interactions
    { user: principal, contract: principal }
    {
        interaction-count: uint,
        first-interaction: uint,
        last-interaction: uint
    }
)

;; Read-only functions
(define-read-only (get-contract-info (contract principal))
    (map-get? registered-contracts contract)
)

(define-read-only (get-contract-metrics (contract principal))
    (map-get? contract-metrics contract)
)

(define-read-only (get-event (contract principal) (event-id uint))
    (map-get? contract-events { contract: contract, event-id: event-id })
)

(define-read-only (get-user-interactions (user principal) (contract principal))
    (map-get? user-interactions { user: user, contract: contract })
)

(define-read-only (is-contract-registered (contract principal))
    (is-some (map-get? registered-contracts contract))
)

(define-read-only (get-platform-fee)
    (var-get platform-fee)
)

;; Public functions
;; Register a contract for analytics tracking
(define-public (register-contract (contract principal) (name (string-ascii 64)))
    (let
        (
            (existing (map-get? registered-contracts contract))
        )
        (asserts! (is-none existing) err-already-registered)
        (ok (map-set registered-contracts contract
            {
                name: name,
                registered-at: block-height,
                total-events: u0,
                is-active: true
            }
        ))
    )
)

;; Track an analytics event
(define-public (track-event 
    (contract principal) 
    (event-name (string-ascii 64)) 
    (data (string-ascii 256)))
    (let
        (
            (contract-info (unwrap! (map-get? registered-contracts contract) err-not-registered))
            (current-event-id (get total-events contract-info))
            (current-metrics (default-to 
                { total-transactions: u0, unique-users: u0, last-activity: u0 }
                (map-get? contract-metrics contract)))
            (user-interaction (map-get? user-interactions { user: tx-sender, contract: contract }))
        )
        ;; Ensure contract is registered and active
        (asserts! (get is-active contract-info) err-not-registered)
        
        ;; Store the event
        (map-set contract-events 
            { contract: contract, event-id: current-event-id }
            {
                event-name: event-name,
                timestamp: block-height,
                block-height: block-height,
                data: data
            }
        )
        
        ;; Update contract info
        (map-set registered-contracts contract
            (merge contract-info { total-events: (+ current-event-id u1) })
        )
        
        ;; Update metrics
        (map-set contract-metrics contract
            {
                total-transactions: (+ (get total-transactions current-metrics) u1),
                unique-users: (if (is-none user-interaction)
                    (+ (get unique-users current-metrics) u1)
                    (get unique-users current-metrics)),
                last-activity: block-height
            }
        )
        
        ;; Update user interactions
        (map-set user-interactions 
            { user: tx-sender, contract: contract }
            (match user-interaction
                interaction {
                    interaction-count: (+ (get interaction-count interaction) u1),
                    first-interaction: (get first-interaction interaction),
                    last-interaction: block-height
                }
                {
                    interaction-count: u1,
                    first-interaction: block-height,
                    last-interaction: block-height
                }
            )
        )
        
        (ok current-event-id)
    )
)

;; Deactivate a contract
(define-public (deactivate-contract (contract principal))
    (let
        (
            (contract-info (unwrap! (map-get? registered-contracts contract) err-not-registered))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set registered-contracts contract
            (merge contract-info { is-active: false })
        ))
    )
)

;; Reactivate a contract
(define-public (activate-contract (contract principal))
    (let
        (
            (contract-info (unwrap! (map-get? registered-contracts contract) err-not-registered))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set registered-contracts contract
            (merge contract-info { is-active: true })
        ))
    )
)

;; Update platform fee (admin only)
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set platform-fee new-fee))
    )
)

;; Initialize
(begin
    (map-set registered-contracts contract-owner
        {
            name: "ClarityScope",
            registered-at: block-height,
            total-events: u0,
            is-active: true
        }
    )
)