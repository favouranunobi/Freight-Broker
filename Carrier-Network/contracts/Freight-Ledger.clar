;; DecentralizedFreightHub - Multi-Carrier Logistics Management Platform
;; 
;; A comprehensive smart contract system for managing freight shipments across multiple carriers.
;; This contract provides a trustless escrow system, competitive bidding marketplace, and automated
;; payment distribution for logistics operations. Features include carrier reputation management,
;; dispute resolution mechanisms, and platform fee collection.

;; ERROR CONSTANTS
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-INVALID-STATUS-TRANSITION (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-DUPLICATE-ENTRY (err u105))
(define-constant ERR-INVALID-AMOUNT-VALUE (err u106))
(define-constant ERR-CARRIER-NOT-APPROVED (err u107))
(define-constant ERR-SHIPMENT-LOCKED (err u108))
(define-constant ERR-INVALID-RATING-RANGE (err u109))
(define-constant ERR-BID-NOT-ACCEPTED (err u110))
(define-constant ERR-INVALID-INPUT (err u111))

;; SHIPMENT STATUS CONSTANTS
(define-constant SHIPMENT-STATUS-PENDING u0)
(define-constant SHIPMENT-STATUS-CARRIER-ASSIGNED u1)
(define-constant SHIPMENT-STATUS-IN-TRANSIT u2)
(define-constant SHIPMENT-STATUS-COMPLETED u3)
(define-constant SHIPMENT-STATUS-DISPUTE-OPEN u4)
(define-constant SHIPMENT-STATUS-CANCELLED u5)

;; CONFIGURATION CONSTANTS
(define-constant CONTRACT-ADMINISTRATOR tx-sender)
(define-constant MAX-PLATFORM-FEE-BASIS-POINTS u1000) ;; 10% maximum
(define-constant MIN-CARRIER-RATING u1)
(define-constant MAX-CARRIER-RATING u5)
(define-constant BASIS-POINTS-DIVISOR u10000)

;; STATE VARIABLES
(define-data-var next-shipment-identifier uint u0)
(define-data-var platform-fee-basis-points uint u250) ;; 2.5% default fee

;; DATA STRUCTURES
;; Carrier Profile Storage
(define-map carrier-registry
  principal 
  {
    business-name: (string-ascii 50),
    is-approved: bool,
    average-rating: uint,
    completed-delivery-count: uint
  }
)

;; Shipment Record Storage
(define-map shipment-registry
  uint
  {
    shipment-creator: principal,
    assigned-carrier: (optional principal),
    pickup-location: (string-ascii 100),
    delivery-location: (string-ascii 100),
    cargo-weight-kg: uint,
    declared-cargo-value: uint,
    total-payment-amount: uint,
    current-status: uint,
    creation-block-height: uint,
    assignment-block-height: (optional uint),
    completion-block-height: (optional uint),
    dispute-description: (optional (string-ascii 200))
  }
)

;; Carrier Bid Storage
(define-map carrier-bid-registry
  {shipment-identifier: uint, bidder-address: principal}
  {
    proposed-payment-amount: uint,
    bid-submission-block: uint,
    is-bid-accepted: bool
  }
)

;; Escrow Account Storage
(define-map shipment-escrow-accounts
  uint
  uint
)

;; INPUT VALIDATION HELPERS
(define-private (validate-string-not-empty (str (string-ascii 100)))
  (> (len str) u0)
)

(define-private (validate-business-name (name (string-ascii 50)))
  (> (len name) u0)
)

(define-private (validate-principal-not-contract-admin (address principal))
  (not (is-eq address CONTRACT-ADMINISTRATOR))
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-carrier-profile (carrier-wallet-address principal))
  (map-get? carrier-registry carrier-wallet-address)
)

(define-read-only (get-shipment-details (shipment-identifier uint))
  (map-get? shipment-registry shipment-identifier)
)

(define-read-only (get-carrier-bid-details (shipment-identifier uint) (carrier-wallet-address principal))
  (map-get? carrier-bid-registry {shipment-identifier: shipment-identifier, bidder-address: carrier-wallet-address})
)

(define-read-only (get-shipment-escrow-amount (shipment-identifier uint))
  (default-to u0 (map-get? shipment-escrow-accounts shipment-identifier))
)

(define-read-only (calculate-platform-fee (total-payment-amount uint))
  (/ (* total-payment-amount (var-get platform-fee-basis-points)) BASIS-POINTS-DIVISOR)
)

(define-read-only (calculate-carrier-net-payment (total-payment-amount uint))
  (- total-payment-amount (calculate-platform-fee total-payment-amount))
)

(define-read-only (get-next-shipment-id)
  (var-get next-shipment-identifier)
)

(define-read-only (get-current-platform-fee-rate)
  (var-get platform-fee-basis-points)
)

;; CARRIER MANAGEMENT FUNCTIONS
(define-public (register-as-carrier (business-name (string-ascii 50)))
  (let
    (
      (caller-wallet-address tx-sender)
      (validated-name business-name)
    )
    ;; Validate business name is not empty
    (asserts! (validate-business-name validated-name) ERR-INVALID-INPUT)
    ;; Ensure carrier doesn't already exist
    (asserts! (is-none (map-get? carrier-registry caller-wallet-address)) ERR-DUPLICATE-ENTRY)
    
    (ok (map-set carrier-registry caller-wallet-address {
      business-name: validated-name,
      is-approved: false,
      average-rating: u0,
      completed-delivery-count: u0
    }))
  )
)

(define-public (approve-carrier-registration (carrier-wallet-address principal))
  (let
    (
      (validated-address carrier-wallet-address)
    )
    ;; Only admin can approve carriers
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY)
    ;; Validate the address exists and is not the contract admin
    (asserts! (validate-principal-not-contract-admin validated-address) ERR-INVALID-INPUT)
    
    (match (map-get? carrier-registry validated-address)
      existing-carrier-profile
        (ok (map-set carrier-registry validated-address 
          (merge existing-carrier-profile {is-approved: true})))
      ERR-NOT-FOUND
    )
  )
)

(define-public (revoke-carrier-approval (carrier-wallet-address principal))
  (let
    (
      (validated-address carrier-wallet-address)
    )
    ;; Only admin can revoke approval
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY)
    ;; Validate the address exists and is not the contract admin
    (asserts! (validate-principal-not-contract-admin validated-address) ERR-INVALID-INPUT)
    
    (match (map-get? carrier-registry validated-address)
      existing-carrier-profile
        (ok (map-set carrier-registry validated-address 
          (merge existing-carrier-profile {is-approved: false})))
      ERR-NOT-FOUND
    )
  )
)

(define-public (submit-carrier-rating (carrier-wallet-address principal) (rating-value uint))
  (let
    (
      (validated-address carrier-wallet-address)
      (validated-rating rating-value)
      (carrier-profile (unwrap! (map-get? carrier-registry validated-address) ERR-NOT-FOUND))
      (existing-average-rating (get average-rating carrier-profile))
      (total-completed-deliveries (get completed-delivery-count carrier-profile))
      (calculated-new-average 
        (if (is-eq total-completed-deliveries u0)
          validated-rating
          (/ (+ (* existing-average-rating total-completed-deliveries) validated-rating) 
             (+ total-completed-deliveries u1))
        )
      )
    )
    ;; Validate rating is within acceptable range
    (asserts! (<= validated-rating MAX-CARRIER-RATING) ERR-INVALID-RATING-RANGE)
    (asserts! (>= validated-rating MIN-CARRIER-RATING) ERR-INVALID-RATING-RANGE)
    ;; Validate address is not the contract admin
    (asserts! (validate-principal-not-contract-admin validated-address) ERR-INVALID-INPUT)
    
    (ok (map-set carrier-registry validated-address
      (merge carrier-profile {average-rating: calculated-new-average})
    ))
  )
)

;; SHIPMENT CREATION & CANCELLATION
(define-public (create-new-shipment 
  (pickup-location (string-ascii 100))
  (delivery-location (string-ascii 100))
  (cargo-weight-kg uint)
  (declared-cargo-value uint)
  (total-payment-amount uint))
  (let
    (
      (new-shipment-identifier (+ (var-get next-shipment-identifier) u1))
      (shipper-wallet-address tx-sender)
      (validated-pickup pickup-location)
      (validated-delivery delivery-location)
      (validated-value declared-cargo-value)
    )
    ;; Validate payment and weight
    (asserts! (> total-payment-amount u0) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (> cargo-weight-kg u0) ERR-INVALID-AMOUNT-VALUE)
    ;; Validate cargo value is reasonable (not zero for declared value)
    (asserts! (> validated-value u0) ERR-INVALID-AMOUNT-VALUE)
    ;; Validate location strings are not empty
    (asserts! (validate-string-not-empty validated-pickup) ERR-INVALID-INPUT)
    (asserts! (validate-string-not-empty validated-delivery) ERR-INVALID-INPUT)
    
    ;; Lock payment in contract escrow
    (try! (stx-transfer? total-payment-amount shipper-wallet-address (as-contract tx-sender)))
    
    ;; Initialize shipment record
    (map-set shipment-registry new-shipment-identifier {
      shipment-creator: shipper-wallet-address,
      assigned-carrier: none,
      pickup-location: validated-pickup,
      delivery-location: validated-delivery,
      cargo-weight-kg: cargo-weight-kg,
      declared-cargo-value: validated-value,
      total-payment-amount: total-payment-amount,
      current-status: SHIPMENT-STATUS-PENDING,
      creation-block-height: stacks-block-height,
      assignment-block-height: none,
      completion-block-height: none,
      dispute-description: none
    })
    
    ;; Record escrow balance
    (map-set shipment-escrow-accounts new-shipment-identifier total-payment-amount)
    
    ;; Increment identifier counter
    (var-set next-shipment-identifier new-shipment-identifier)
    
    (ok new-shipment-identifier)
  )
)

(define-public (cancel-pending-shipment (shipment-identifier uint))
  (let
    (
      (caller-wallet-address tx-sender)
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
      (escrowed-payment-amount (unwrap! (map-get? shipment-escrow-accounts shipment-identifier) ERR-NOT-FOUND))
    )
    (asserts! (is-eq caller-wallet-address (get shipment-creator shipment-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-status shipment-details) SHIPMENT-STATUS-PENDING) ERR-INVALID-STATUS-TRANSITION)
    
    ;; Return escrowed funds to shipper
    (try! (as-contract (stx-transfer? escrowed-payment-amount tx-sender caller-wallet-address)))
    (map-delete shipment-escrow-accounts shipment-identifier)
    
    (ok (map-set shipment-registry shipment-identifier
      (merge shipment-details {current-status: SHIPMENT-STATUS-CANCELLED})
    ))
  )
)

;; BIDDING SYSTEM FUNCTIONS
(define-public (submit-carrier-bid (shipment-identifier uint) (proposed-payment-amount uint))
  (let
    (
      (bidder-wallet-address tx-sender)
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
      (carrier-profile (unwrap! (map-get? carrier-registry bidder-wallet-address) ERR-NOT-FOUND))
    )
    (asserts! (get is-approved carrier-profile) ERR-CARRIER-NOT-APPROVED)
    (asserts! (is-eq (get current-status shipment-details) SHIPMENT-STATUS-PENDING) ERR-INVALID-STATUS-TRANSITION)
    (asserts! (> proposed-payment-amount u0) ERR-INVALID-AMOUNT-VALUE)
    
    (ok (map-set carrier-bid-registry 
      {shipment-identifier: shipment-identifier, bidder-address: bidder-wallet-address}
      {
        proposed-payment-amount: proposed-payment-amount,
        bid-submission-block: stacks-block-height,
        is-bid-accepted: false
      }
    ))
  )
)

(define-public (accept-carrier-bid (shipment-identifier uint) (selected-carrier-address principal))
  (let
    (
      (caller-wallet-address tx-sender)
      (validated-carrier selected-carrier-address)
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
      (bid-details (unwrap! (map-get? carrier-bid-registry 
        {shipment-identifier: shipment-identifier, bidder-address: validated-carrier}) ERR-NOT-FOUND))
      (carrier-profile (unwrap! (map-get? carrier-registry validated-carrier) ERR-NOT-FOUND))
    )
    (asserts! (is-eq caller-wallet-address (get shipment-creator shipment-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-status shipment-details) SHIPMENT-STATUS-PENDING) ERR-INVALID-STATUS-TRANSITION)
    (asserts! (get is-approved carrier-profile) ERR-CARRIER-NOT-APPROVED)
    ;; Validate carrier address
    (asserts! (validate-principal-not-contract-admin validated-carrier) ERR-INVALID-INPUT)
    
    ;; Mark bid as accepted
    (map-set carrier-bid-registry 
      {shipment-identifier: shipment-identifier, bidder-address: validated-carrier}
      (merge bid-details {is-bid-accepted: true})
    )
    
    ;; Assign carrier to shipment
    (ok (map-set shipment-registry shipment-identifier
      (merge shipment-details {
        assigned-carrier: (some validated-carrier),
        current-status: SHIPMENT-STATUS-CARRIER-ASSIGNED,
        assignment-block-height: (some stacks-block-height)
      })
    ))
  )
)

;; SHIPMENT LIFECYCLE FUNCTIONS
(define-public (initiate-shipment-transit (shipment-identifier uint))
  (let
    (
      (caller-wallet-address tx-sender)
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (some caller-wallet-address) (get assigned-carrier shipment-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-status shipment-details) SHIPMENT-STATUS-CARRIER-ASSIGNED) ERR-INVALID-STATUS-TRANSITION)
    
    (ok (map-set shipment-registry shipment-identifier
      (merge shipment-details {current-status: SHIPMENT-STATUS-IN-TRANSIT})
    ))
  )
)

(define-public (finalize-shipment-delivery (shipment-identifier uint))
  (let
    (
      (caller-wallet-address tx-sender)
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
      (carrier-wallet-address (unwrap! (get assigned-carrier shipment-details) ERR-NOT-FOUND))
      (total-payment-amount (get total-payment-amount shipment-details))
      (platform-fee-amount (calculate-platform-fee total-payment-amount))
      (carrier-net-payment-amount (- total-payment-amount platform-fee-amount))
      (carrier-profile (unwrap! (map-get? carrier-registry carrier-wallet-address) ERR-NOT-FOUND))
    )
    (asserts! (is-eq caller-wallet-address (get shipment-creator shipment-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-status shipment-details) SHIPMENT-STATUS-IN-TRANSIT) ERR-INVALID-STATUS-TRANSITION)
    
    ;; Distribute payment to carrier
    (try! (as-contract (stx-transfer? carrier-net-payment-amount tx-sender carrier-wallet-address)))
    
    ;; Transfer platform fee to administrator
    (try! (as-contract (stx-transfer? platform-fee-amount tx-sender CONTRACT-ADMINISTRATOR)))
    
    ;; Clear escrow record
    (map-delete shipment-escrow-accounts shipment-identifier)
    
    ;; Update carrier statistics
    (map-set carrier-registry carrier-wallet-address
      (merge carrier-profile {
        completed-delivery-count: (+ (get completed-delivery-count carrier-profile) u1)
      })
    )
    
    ;; Mark shipment as completed
    (ok (map-set shipment-registry shipment-identifier
      (merge shipment-details {
        current-status: SHIPMENT-STATUS-COMPLETED,
        completion-block-height: (some stacks-block-height)
      })
    ))
  )
)

;; DISPUTE MANAGEMENT FUNCTIONS
(define-public (open-shipment-dispute (shipment-identifier uint) (dispute-description (string-ascii 200)))
  (let
    (
      (caller-wallet-address tx-sender)
      (validated-description dispute-description)
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
    )
    ;; Validate dispute description is not empty
    (asserts! (> (len validated-description) u0) ERR-INVALID-INPUT)
    
    (asserts! (or 
      (is-eq caller-wallet-address (get shipment-creator shipment-details))
      (is-eq (some caller-wallet-address) (get assigned-carrier shipment-details))
    ) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (or
      (is-eq (get current-status shipment-details) SHIPMENT-STATUS-IN-TRANSIT)
      (is-eq (get current-status shipment-details) SHIPMENT-STATUS-CARRIER-ASSIGNED)
    ) ERR-INVALID-STATUS-TRANSITION)
    
    (ok (map-set shipment-registry shipment-identifier
      (merge shipment-details {
        current-status: SHIPMENT-STATUS-DISPUTE-OPEN,
        dispute-description: (some validated-description)
      })
    ))
  )
)

(define-public (resolve-shipment-dispute 
  (shipment-identifier uint) 
  (should-refund-shipper bool))
  (let
    (
      (shipment-details (unwrap! (map-get? shipment-registry shipment-identifier) ERR-NOT-FOUND))
      (escrowed-payment-amount (unwrap! (map-get? shipment-escrow-accounts shipment-identifier) ERR-NOT-FOUND))
      (carrier-wallet-address (unwrap! (get assigned-carrier shipment-details) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY)
    (asserts! (is-eq (get current-status shipment-details) SHIPMENT-STATUS-DISPUTE-OPEN) ERR-INVALID-STATUS-TRANSITION)
    
    (if should-refund-shipper
      ;; Resolution: Refund shipper completely
      (begin
        (try! (as-contract (stx-transfer? escrowed-payment-amount tx-sender (get shipment-creator shipment-details))))
        (map-delete shipment-escrow-accounts shipment-identifier)
        (ok (map-set shipment-registry shipment-identifier
          (merge shipment-details {current-status: SHIPMENT-STATUS-CANCELLED})
        ))
      )
      ;; Resolution: Pay carrier (deduct platform fee)
      (let
        (
          (platform-fee-amount (calculate-platform-fee escrowed-payment-amount))
          (carrier-net-payment-amount (- escrowed-payment-amount platform-fee-amount))
        )
        (try! (as-contract (stx-transfer? carrier-net-payment-amount tx-sender carrier-wallet-address)))
        (try! (as-contract (stx-transfer? platform-fee-amount tx-sender CONTRACT-ADMINISTRATOR)))
        (map-delete shipment-escrow-accounts shipment-identifier)
        (ok (map-set shipment-registry shipment-identifier
          (merge shipment-details {
            current-status: SHIPMENT-STATUS-COMPLETED,
            completion-block-height: (some stacks-block-height)
          })
        ))
      )
    )
  )
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (update-platform-fee-rate (new-fee-basis-points uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY)
    (asserts! (<= new-fee-basis-points MAX-PLATFORM-FEE-BASIS-POINTS) ERR-INVALID-AMOUNT-VALUE)
    (ok (var-set platform-fee-basis-points new-fee-basis-points))
  )
)