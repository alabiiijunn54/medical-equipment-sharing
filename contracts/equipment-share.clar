;; title: equipment-share
;; version: 1.0.0  
;; summary: Hospital equipment sharing network
;; description: Track medical equipment availability, schedule transfers, monitor usage, and automate rental billing

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u404))
(define-constant ERR-FACILITY-NOT-FOUND (err u405))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-EQUIPMENT-UNAVAILABLE (err u406))
(define-constant ERR-RENTAL-NOT-FOUND (err u407))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-RENTAL-DURATION u24) ;; 24 hours minimum
(define-constant PLATFORM-FEE-RATE u200) ;; 2% platform fee

;; Data variables
(define-data-var next-equipment-id uint u1)
(define-data-var next-facility-id uint u1) 
(define-data-var next-rental-id uint u1)

;; Healthcare facility registry
(define-map facilities
  uint
  {
    name: (string-utf8 100),
    admin: principal,
    location: (string-utf8 200),
    license-number: (string-ascii 50),
    equipment-count: uint,
    total-earnings: uint,
    active: bool
  }
)

;; Medical equipment registry
(define-map equipment
  uint
  {
    facility-id: uint,
    name: (string-utf8 100),
    category: (string-ascii 50),
    model: (string-utf8 100),
    serial-number: (string-ascii 100),
    purchase-date: uint,
    condition: (string-utf8 20),
    hourly-rate: uint,
    available: bool,
    location: (string-utf8 200),
    last-maintenance: uint,
    total-usage-hours: uint
  }
)

;; Equipment rental records
(define-map rentals
  uint
  {
    equipment-id: uint,
    renter-facility-id: uint,
    owner-facility-id: uint,
    start-time: uint,
    end-time: uint,
    hourly-rate: uint,
    total-cost: uint,
    status: (string-utf8 20),
    usage-hours: uint
  }
)

;; Private functions
(define-private (calculate-rental-cost (hours uint) (rate uint))
  (* hours rate)
)

(define-private (is-facility-admin (facility-id uint) (user principal))
  (match (map-get? facilities facility-id)
    facility (is-eq (get admin facility) user)
    false
  )
)

;; Public functions

;; Register healthcare facility
(define-public (register-facility
    (name (string-utf8 100))
    (location (string-utf8 200))
    (license-number (string-ascii 50))
  )
  (let ((facility-id (var-get next-facility-id)))
    (map-set facilities facility-id
      {
        name: name,
        admin: tx-sender,
        location: location,
        license-number: license-number,
        equipment-count: u0,
        total-earnings: u0,
        active: true
      }
    )
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)
  )
)

;; Register medical equipment
(define-public (register-equipment
    (facility-id uint)
    (name (string-utf8 100))
    (category (string-ascii 50))
    (model (string-utf8 100))
    (serial-number (string-ascii 100))
    (hourly-rate uint)
  )
  (let ((equipment-id (var-get next-equipment-id)))
    (asserts! (is-facility-admin facility-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
    
    (map-set equipment equipment-id
      {
        facility-id: facility-id,
        name: name,
        category: category,
        model: model,
        serial-number: serial-number,
        purchase-date: stacks-block-height,
        condition: u"excellent",
        hourly-rate: hourly-rate,
        available: true,
        location: u"available",
        last-maintenance: stacks-block-height,
        total-usage-hours: u0
      }
    )
    
    ;; Update facility equipment count
    (let ((facility (unwrap! (map-get? facilities facility-id) ERR-FACILITY-NOT-FOUND)))
      (map-set facilities facility-id
        (merge facility {
          equipment-count: (+ (get equipment-count facility) u1)
        })
      )
    )
    
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

;; Rent equipment
(define-public (rent-equipment
    (equipment-id uint)
    (renter-facility-id uint)
    (duration-hours uint)
  )
  (let (
    (rental-id (var-get next-rental-id))
    (equip (unwrap! (map-get? equipment equipment-id) ERR-EQUIPMENT-NOT-FOUND))
    (total-cost (calculate-rental-cost duration-hours (get hourly-rate equip)))
    (platform-fee (/ (* total-cost PLATFORM-FEE-RATE) u10000))
    (owner-payment (- total-cost platform-fee))
  )
    (asserts! (is-facility-admin renter-facility-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get available equip) ERR-EQUIPMENT-UNAVAILABLE)
    (asserts! (>= duration-hours MIN-RENTAL-DURATION) ERR-INVALID-AMOUNT)
    
    ;; Transfer payment
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    
    ;; Create rental record
    (map-set rentals rental-id
      {
        equipment-id: equipment-id,
        renter-facility-id: renter-facility-id,
        owner-facility-id: (get facility-id equip),
        start-time: stacks-block-height,
        end-time: (+ stacks-block-height duration-hours),
        hourly-rate: (get hourly-rate equip),
        total-cost: total-cost,
        status: u"active",
        usage-hours: duration-hours
      }
    )
    
    ;; Mark equipment as unavailable
    (map-set equipment equipment-id
      (merge equip {
        available: false,
        location: u"rented"
      })
    )
    
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

;; Return equipment and process payment
(define-public (return-equipment (rental-id uint))
  (let (
    (rental (unwrap! (map-get? rentals rental-id) ERR-RENTAL-NOT-FOUND))
    (equipment-id (get equipment-id rental))
    (equip (unwrap! (map-get? equipment equipment-id) ERR-EQUIPMENT-NOT-FOUND))
    (owner-facility (unwrap! (map-get? facilities (get owner-facility-id rental)) ERR-FACILITY-NOT-FOUND))
    (total-cost (get total-cost rental))
    (platform-fee (/ (* total-cost PLATFORM-FEE-RATE) u10000))
    (owner-payment (- total-cost platform-fee))
  )
    (asserts! (is-facility-admin (get renter-facility-id rental) tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; Transfer payment to equipment owner
    (try! (as-contract (stx-transfer? owner-payment tx-sender (get admin owner-facility))))
    
    ;; Transfer platform fee to contract owner  
    (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT-OWNER)))
    
    ;; Update rental status
    (map-set rentals rental-id
      (merge rental { status: u"completed" })
    )
    
    ;; Mark equipment as available again
    (map-set equipment equipment-id
      (merge equip {
        available: true,
        location: u"available",
        total-usage-hours: (+ (get total-usage-hours equip) (get usage-hours rental))
      })
    )
    
    ;; Update facility earnings
    (map-set facilities (get owner-facility-id rental)
      (merge owner-facility {
        total-earnings: (+ (get total-earnings owner-facility) owner-payment)
      })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-facility-info (facility-id uint))
  (map-get? facilities facility-id)
)

(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? equipment equipment-id)
)

(define-read-only (get-rental-info (rental-id uint))
  (map-get? rentals rental-id)
)

(define-read-only (get-platform-stats)
  {
    total-facilities: (var-get next-facility-id),
    total-equipment: (var-get next-equipment-id),
    total-rentals: (var-get next-rental-id)
  }
)
