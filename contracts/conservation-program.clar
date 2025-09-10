
;; Conservation Program Smart Contract
;; Manages sustainable farming practices, monitoring, and incentive payments

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-FARMER-NOT-FOUND (err u101))
(define-constant ERR-PRACTICE-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-ADOPTED (err u103))
(define-constant ERR-NOT-ADOPTED (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS (err u105))
(define-constant ERR-INVALID-VERIFICATION (err u106))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map farmers principal {
    name: (string-ascii 50),
    location: (string-ascii 100),
    farm-size: uint,
    certified: bool
})

(define-map conservation-practices uint {
    name: (string-ascii 50),
    description: (string-ascii 200),
    incentive-rate: uint,
    monitoring-required: bool,
    active: bool
})

(define-map farmer-practices {farmer: principal, practice-id: uint} {
    adoption-date: uint,
    verified: bool,
    last-monitoring: uint,
    compliance-score: uint
})

(define-map monitoring-data {farmer: principal, practice-id: uint, timestamp: uint} {
    measurement-type: (string-ascii 30),
    value: uint,
    unit: (string-ascii 10),
    verified: bool
})

;; Variables
(define-data-var next-practice-id uint u1)
(define-data-var contract-balance uint u0)
(define-data-var total-farmers uint u0)

;; Admin functions
(define-public (register-farmer (farmer principal) (name (string-ascii 50)) (location (string-ascii 100)) (farm-size uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (map-set farmers farmer {
            name: name,
            location: location,
            farm-size: farm-size,
            certified: false
        })
        (var-set total-farmers (+ (var-get total-farmers) u1))
        (ok true)
    )
)

(define-public (add-conservation-practice (name (string-ascii 50)) (description (string-ascii 200)) (incentive-rate uint))
    (let ((practice-id (var-get next-practice-id)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (map-set conservation-practices practice-id {
            name: name,
            description: description,
            incentive-rate: incentive-rate,
            monitoring-required: true,
            active: true
        })
        (var-set next-practice-id (+ practice-id u1))
        (ok practice-id)
    )
)

(define-public (certify-farmer (farmer principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? farmers farmer)) ERR-FARMER-NOT-FOUND)
        (map-set farmers farmer (merge (unwrap-panic (map-get? farmers farmer)) {certified: true}))
        (ok true)
    )
)

;; Farmer functions
(define-public (adopt-practice (practice-id uint))
    (let ((farmer tx-sender)
          (current-block stacks-block-height))
        (asserts! (is-some (map-get? farmers farmer)) ERR-FARMER-NOT-FOUND)
        (asserts! (is-some (map-get? conservation-practices practice-id)) ERR-PRACTICE-NOT-FOUND)
        (asserts! (is-none (map-get? farmer-practices {farmer: farmer, practice-id: practice-id})) ERR-ALREADY-ADOPTED)
        
        (map-set farmer-practices {farmer: farmer, practice-id: practice-id} {
            adoption-date: current-block,
            verified: false,
            last-monitoring: u0,
            compliance-score: u0
        })
        (ok true)
    )
)

(define-public (submit-monitoring-data (practice-id uint) (measurement-type (string-ascii 30)) (value uint) (unit (string-ascii 10)))
    (let ((farmer tx-sender)
          (current-block stacks-block-height))
        (asserts! (is-some (map-get? farmers farmer)) ERR-FARMER-NOT-FOUND)
        (asserts! (is-some (map-get? farmer-practices {farmer: farmer, practice-id: practice-id})) ERR-NOT-ADOPTED)
        
        (map-set monitoring-data {farmer: farmer, practice-id: practice-id, timestamp: current-block} {
            measurement-type: measurement-type,
            value: value,
            unit: unit,
            verified: false
        })
        
        ;; Update last monitoring timestamp
        (map-set farmer-practices {farmer: farmer, practice-id: practice-id}
            (merge (unwrap-panic (map-get? farmer-practices {farmer: farmer, practice-id: practice-id}))
                   {last-monitoring: current-block}))
        (ok true)
    )
)

;; Verification functions
(define-public (verify-practice (farmer principal) (practice-id uint) (compliance-score uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? farmer-practices {farmer: farmer, practice-id: practice-id})) ERR-NOT-ADOPTED)
        
        (map-set farmer-practices {farmer: farmer, practice-id: practice-id}
            (merge (unwrap-panic (map-get? farmer-practices {farmer: farmer, practice-id: practice-id}))
                   {verified: true, compliance-score: compliance-score}))
        (ok true)
    )
)

(define-public (calculate-incentive (farmer principal) (practice-id uint))
    (let ((farmer-practice (map-get? farmer-practices {farmer: farmer, practice-id: practice-id}))
          (practice (map-get? conservation-practices practice-id))
          (farmer-info (map-get? farmers farmer)))
        (asserts! (is-some farmer-practice) ERR-NOT-ADOPTED)
        (asserts! (is-some practice) ERR-PRACTICE-NOT-FOUND)
        (asserts! (is-some farmer-info) ERR-FARMER-NOT-FOUND)
        
        (let ((compliance (get compliance-score (unwrap-panic farmer-practice)))
              (incentive-rate (get incentive-rate (unwrap-panic practice)))
              (farm-size (get farm-size (unwrap-panic farmer-info))))
            (ok (* (* incentive-rate farm-size) (/ compliance u100)))
        )
    )
)

(define-public (process-payment (farmer principal) (practice-id uint))
    (let ((incentive-result (calculate-incentive farmer practice-id)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (if (is-ok incentive-result)
            (let ((payment-amount (unwrap-panic incentive-result)))
                (asserts! (>= (var-get contract-balance) payment-amount) ERR-INSUFFICIENT-FUNDS)
                (var-set contract-balance (- (var-get contract-balance) payment-amount))
                (ok payment-amount)
            )
            incentive-result
        )
    )
)

;; Read-only functions
(define-read-only (get-farmer (farmer principal))
    (map-get? farmers farmer)
)

(define-read-only (get-conservation-practice (practice-id uint))
    (map-get? conservation-practices practice-id)
)

(define-read-only (get-farmer-practice (farmer principal) (practice-id uint))
    (map-get? farmer-practices {farmer: farmer, practice-id: practice-id})
)

(define-read-only (get-monitoring-data (farmer principal) (practice-id uint) (timestamp uint))
    (map-get? monitoring-data {farmer: farmer, practice-id: practice-id, timestamp: timestamp})
)

(define-read-only (get-contract-balance)
    (var-get contract-balance)
)

(define-read-only (get-total-farmers)
    (var-get total-farmers)
)

;; Fund management
(define-public (fund-contract (amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set contract-balance (+ (var-get contract-balance) amount))
        (ok true)
    )
)
