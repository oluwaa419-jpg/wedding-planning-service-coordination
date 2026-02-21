;; title: wedding_planning_service_coordination
;; version: 1.0.0
;; summary: Smart contract for Wedding Planning Service Coordination

;; Error codes
(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-INVALID-STATUS (err u3))
(define-constant ERR-INSUFFICIENT-BALANCE (err u4))
(define-constant ERR-ALREADY-EXISTS (err u5))
(define-constant ERR-INVALID-DATE (err u6))

;; Data structures
(define-map weddings
  { wedding-id: uint }
  {
    couple-principal: principal,
    wedding-date: uint,
    budget: uint,
    status: (string-ascii 20),
    created-at: uint,
    venue: (string-ascii 100),
    guest-count: uint
  }
)

(define-map services
  { service-id: uint }
  {
    wedding-id: uint,
    service-provider: principal,
    service-type: (string-ascii 50),
    cost: uint,
    status: (string-ascii 20),
    scheduled-date: uint,
    booked-at: uint
  }
)

(define-map payments
  { payment-id: uint }
  {
    wedding-id: uint,
    service-id: uint,
    amount: uint,
    payer: principal,
    payee: principal,
    status: (string-ascii 20),
    payment-date: uint
  }
)

(define-map wedding-budget-tracker
  { wedding-id: uint }
  {
    total-spent: uint,
    total-remaining: uint,
    last-updated: uint
  }
)

;; State variables
(define-data-var next-wedding-id uint u0)
(define-data-var next-service-id uint u0)
(define-data-var next-payment-id uint u0)
(define-data-var contract-owner principal tx-sender)

;; Create a new wedding
(define-public (create-wedding
  (venue (string-ascii 100))
  (wedding-date uint)
  (budget uint)
  (guest-count uint))
  (let ((wedding-id (var-get next-wedding-id)))
    (asserts! (> wedding-date block-height) ERR-INVALID-DATE)
    (asserts! (> budget u0) ERR-INVALID-STATUS)
    (map-set weddings
      { wedding-id: wedding-id }
      {
        couple-principal: tx-sender,
        wedding-date: wedding-date,
        budget: budget,
        status: "planning",
        created-at: block-height,
        venue: venue,
        guest-count: guest-count
      }
    )
    (map-set wedding-budget-tracker
      { wedding-id: wedding-id }
      {
        total-spent: u0,
        total-remaining: budget,
        last-updated: block-height
      }
    )
    (var-set next-wedding-id (+ wedding-id u1))
    (ok wedding-id)
  )
)

;; Book a service for a wedding
(define-public (book-service
  (wedding-id uint)
  (service-type (string-ascii 50))
  (cost uint)
  (scheduled-date uint))
  (let (
    (wedding (map-get? weddings { wedding-id: wedding-id }))
    (service-id (var-get next-service-id))
    (budget-tracker (map-get? wedding-budget-tracker { wedding-id: wedding-id }))
  )
    (asserts! (is-some wedding) ERR-NOT-FOUND)
    (asserts! (is-some budget-tracker) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get couple-principal (unwrap! wedding ERR-NOT-FOUND))) ERR-UNAUTHORIZED)
    (asserts! (<= cost (get total-remaining (unwrap! budget-tracker ERR-NOT-FOUND))) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> scheduled-date block-height) ERR-INVALID-DATE)
    
    (map-set services
      { service-id: service-id }
      {
        wedding-id: wedding-id,
        service-provider: tx-sender,
        service-type: service-type,
        cost: cost,
        status: "booked",
        scheduled-date: scheduled-date,
        booked-at: block-height
      }
    )
    (var-set next-service-id (+ service-id u1))
    (ok service-id)
  )
)

;; Process payment for a service
(define-public (pay-for-service (service-id uint) (amount uint))
  (let (
    (service (map-get? services { service-id: service-id }))
    (payment-id (var-get next-payment-id))
  )
    (asserts! (is-some service) ERR-NOT-FOUND)
    (let (
      (unwrapped-service (unwrap! service ERR-NOT-FOUND))
      (wedding-id (get wedding-id unwrapped-service))
      (budget-tracker (map-get? wedding-budget-tracker { wedding-id: wedding-id }))
    )
      (asserts! (is-some budget-tracker) ERR-NOT-FOUND)
      (asserts! (is-eq (get status unwrapped-service) "booked") ERR-INVALID-STATUS)
      (asserts! (<= amount (get cost unwrapped-service)) ERR-INSUFFICIENT-BALANCE)
      (let (
        (unwrapped-tracker (unwrap! budget-tracker ERR-NOT-FOUND))
      )
        (map-set payments
          { payment-id: payment-id }
          {
            wedding-id: wedding-id,
            service-id: service-id,
            amount: amount,
            payer: tx-sender,
            payee: (get service-provider unwrapped-service),
            status: "completed",
            payment-date: block-height
          }
        )
        
        (map-set wedding-budget-tracker
          { wedding-id: wedding-id }
          {
            total-spent: (+ (get total-spent unwrapped-tracker) amount),
            total-remaining: (- (get total-remaining unwrapped-tracker) amount),
            last-updated: block-height
          }
        )
        
        (map-set services
          { service-id: service-id }
          (merge unwrapped-service { status: "paid" })
        )
        
        (var-set next-payment-id (+ payment-id u1))
        (ok payment-id)
      )
    )
  )
)

;; Update wedding status
(define-public (update-wedding-status
  (wedding-id uint)
  (new-status (string-ascii 20)))
  (let ((wedding (map-get? weddings { wedding-id: wedding-id })))
    (asserts! (is-some wedding) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get couple-principal (unwrap! wedding ERR-NOT-FOUND))) ERR-UNAUTHORIZED)
    (asserts! (or (is-eq new-status "planning") (or (is-eq new-status "confirmed") (or (is-eq new-status "completed") (is-eq new-status "cancelled")))) ERR-INVALID-STATUS)
    
    (map-set weddings
      { wedding-id: wedding-id }
      (merge (unwrap! wedding ERR-NOT-FOUND) { status: new-status })
    )
    (ok true)
  )
)

;; Cancel a service booking
(define-public (cancel-service (service-id uint))
  (let (
    (service (map-get? services { service-id: service-id }))
  )
    (asserts! (is-some service) ERR-NOT-FOUND)
    (let (
      (unwrapped-service (unwrap! service ERR-NOT-FOUND))
      (wedding-id (get wedding-id unwrapped-service))
      (wedding (map-get? weddings { wedding-id: wedding-id }))
    )
      (asserts! (is-some wedding) ERR-NOT-FOUND)
      (asserts! (is-eq tx-sender (get couple-principal (unwrap! wedding ERR-NOT-FOUND))) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status unwrapped-service) "booked") ERR-INVALID-STATUS)
      
      (map-set services
        { service-id: service-id }
        (merge unwrapped-service { status: "cancelled" })
      )
      (ok true)
    )
  )
)

;; Read-only functions

(define-read-only (get-wedding (wedding-id uint))
  (map-get? weddings { wedding-id: wedding-id })
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-payment (payment-id uint))
  (map-get? payments { payment-id: payment-id })
)

(define-read-only (get-budget-tracker (wedding-id uint))
  (map-get? wedding-budget-tracker { wedding-id: wedding-id })
)

(define-read-only (get-next-wedding-id)
  (var-get next-wedding-id)
)

(define-read-only (get-next-service-id)
  (var-get next-service-id)
)

(define-read-only (get-next-payment-id)
  (var-get next-payment-id)
)
