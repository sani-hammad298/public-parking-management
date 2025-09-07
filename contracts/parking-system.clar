;; Public Parking Management System
;; Municipal parking system with meter monitoring, violation processing, permit management, and revenue tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-permit-expired (err u103))
(define-constant err-meter-occupied (err u104))
(define-constant err-insufficient-payment (err u105))

;; Data Variables
(define-data-var total-revenue uint u0)
(define-data-var violation-fee uint u50) ;; Default violation fee in STX
(define-data-var hourly-rate uint u10)   ;; Default hourly parking rate in STX

;; Data Maps
(define-map parking-meters
  uint
  {
    location: (string-ascii 100),
    hourly-rate: uint,
    is-active: bool,
    occupied-until: uint,
    current-user: (optional principal)
  }
)

(define-map parking-permits
  principal
  {
    permit-type: (string-ascii 50),
    expiry-block: uint,
    zone: (string-ascii 50),
    is-active: bool
  }
)

(define-map violations
  uint
  {
    meter-id: uint,
    violator: (optional principal),
    violation-type: (string-ascii 100),
    fine-amount: uint,
    block-height: uint,
    is-paid: bool
  }
)

(define-map user-balances
  principal
  uint
)

;; Data variable for tracking violation IDs
(define-data-var next-violation-id uint u1)

;; Public Functions

;; Install a new parking meter
(define-public (install-meter (meter-id uint) (location (string-ascii 100)) (rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set parking-meters meter-id {
      location: location,
      hourly-rate: rate,
      is-active: true,
      occupied-until: u0,
      current-user: none
    }))
  )
)

;; Pay for parking at a specific meter
(define-public (pay-for-parking (meter-id uint) (hours uint) (payment uint))
  (let (
    (meter (unwrap! (map-get? parking-meters meter-id) err-not-found))
    (required-payment (* (get hourly-rate meter) hours))
    (end-time (+ stacks-block-height (* hours u144))) ;; Assuming ~10 min blocks, 144 blocks per day
  )
    (asserts! (get is-active meter) err-not-found)
    (asserts! (<= stacks-block-height (get occupied-until meter)) err-meter-occupied)
    (asserts! (>= payment required-payment) err-insufficient-payment)
    
    ;; Update meter occupation
    (map-set parking-meters meter-id
      (merge meter {
        occupied-until: end-time,
        current-user: (some tx-sender)
      })
    )
    
    ;; Update revenue
    (var-set total-revenue (+ (var-get total-revenue) required-payment))
    
    ;; Return change if overpaid
    (let ((change (- payment required-payment)))
      (if (> change u0)
        (map-set user-balances tx-sender 
          (+ (default-to u0 (map-get? user-balances tx-sender)) change))
        true
      )
    )
    
    (ok end-time)
  )
)

;; Issue a parking permit
(define-public (issue-permit (user principal) (permit-type (string-ascii 50)) (zone (string-ascii 50)) (duration-blocks uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set parking-permits user {
      permit-type: permit-type,
      expiry-block: (+ stacks-block-height duration-blocks),
      zone: zone,
      is-active: true
    }))
  )
)

;; Record a parking violation
(define-public (record-violation (meter-id uint) (violator (optional principal)) (violation-type (string-ascii 100)) (fine-amount uint))
  (let (
    (violation-id (var-get next-violation-id))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set violations violation-id {
      meter-id: meter-id,
      violator: violator,
      violation-type: violation-type,
      fine-amount: fine-amount,
      block-height: stacks-block-height,
      is-paid: false
    })
    
    (var-set next-violation-id (+ violation-id u1))
    (ok violation-id)
  )
)

;; Pay a violation fine
(define-public (pay-violation (violation-id uint) (payment uint))
  (let (
    (violation (unwrap! (map-get? violations violation-id) err-not-found))
  )
    (asserts! (not (get is-paid violation)) err-not-found)
    (asserts! (>= payment (get fine-amount violation)) err-insufficient-payment)
    
    ;; Mark violation as paid
    (map-set violations violation-id
      (merge violation { is-paid: true })
    )
    
    ;; Update revenue
    (var-set total-revenue (+ (var-get total-revenue) (get fine-amount violation)))
    
    ;; Handle overpayment
    (let ((change (- payment (get fine-amount violation))))
      (if (> change u0)
        (map-set user-balances tx-sender 
          (+ (default-to u0 (map-get? user-balances tx-sender)) change))
        true
      )
    )
    
    (ok true)
  )
)

;; Withdraw user balance
(define-public (withdraw-balance)
  (let (
    (balance (default-to u0 (map-get? user-balances tx-sender)))
  )
    (asserts! (> balance u0) err-invalid-amount)
    (map-delete user-balances tx-sender)
    (ok balance)
  )
)

;; Update meter rates (admin only)
(define-public (update-meter-rate (meter-id uint) (new-rate uint))
  (let (
    (meter (unwrap! (map-get? parking-meters meter-id) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set parking-meters meter-id
      (merge meter { hourly-rate: new-rate })
    ))
  )
)

;; Deactivate meter (admin only)
(define-public (deactivate-meter (meter-id uint))
  (let (
    (meter (unwrap! (map-get? parking-meters meter-id) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set parking-meters meter-id
      (merge meter { is-active: false })
    ))
  )
)

;; Read-only Functions

;; Get meter information
(define-read-only (get-meter-info (meter-id uint))
  (map-get? parking-meters meter-id)
)

;; Get permit information
(define-read-only (get-permit-info (user principal))
  (map-get? parking-permits user)
)

;; Check if permit is valid
(define-read-only (is-permit-valid (user principal))
  (match (map-get? parking-permits user)
    permit (and 
             (get is-active permit)
             (> (get expiry-block permit) stacks-block-height)
           )
    false
  )
)

;; Get violation information
(define-read-only (get-violation-info (violation-id uint))
  (map-get? violations violation-id)
)

;; Get total revenue
(define-read-only (get-total-revenue)
  (var-get total-revenue)
)

;; Get user balance
(define-read-only (get-user-balance (user principal))
  (default-to u0 (map-get? user-balances user))
)

;; Check if meter is available
(define-read-only (is-meter-available (meter-id uint))
  (match (map-get? parking-meters meter-id)
    meter (and 
            (get is-active meter)
            (<= (get occupied-until meter) stacks-block-height)
          )
    false
  )
)

;; Get current hourly rate
(define-read-only (get-hourly-rate)
  (var-get hourly-rate)
)

;; Get violation fee
(define-read-only (get-violation-fee)
  (var-get violation-fee)
)


;; title: parking-system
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

