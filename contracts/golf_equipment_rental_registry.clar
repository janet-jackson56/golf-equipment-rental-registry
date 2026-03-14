;; title: golf_equipment_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Golf Equipment Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-RENTAL-ACTIVE u422)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-equipment-id uint u1)
(define-data-var next-rental-id uint u1)

(define-map equipment { id: uint } {
  owner: principal,
  equipment-type: (string-ascii 30),
  brand: (string-ascii 50),
  daily-rate: uint,
  available: bool,
  created-at: uint
})

(define-map rentals { id: uint } {
  equipment-id: uint,
  renter: principal,
  rental-start: uint,
  rental-end: uint,
  total-cost: uint,
  active: bool
})

(define-map equipment-availability { equipment-id: uint } {
  rented-until: uint
})

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { id: equipment-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { id: rental-id })
)

(define-read-only (is-equipment-available (equipment-id uint))
  (match (map-get? equipment-availability { equipment-id: equipment-id })
    availability (< burn-block-height (get rented-until availability))
    true
  )
)

(define-public (register-equipment (equipment-type (string-ascii 30)) (brand (string-ascii 50)) (daily-rate uint))
  (let ((new-id (var-get next-equipment-id)))
    (if (> daily-rate u0)
      (begin
        (map-set equipment { id: new-id } {
          owner: tx-sender,
          equipment-type: equipment-type,
          brand: brand,
          daily-rate: daily-rate,
          available: true,
          created-at: burn-block-height
        })
        (var-set next-equipment-id (+ new-id u1))
        (ok new-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (rent-equipment (equipment-id uint) (rental-days uint))
  (match (map-get? equipment { id: equipment-id })
    equip (let ((cost (* (get daily-rate equip) rental-days))
               (new-rental-id (var-get next-rental-id))
               (end-block (+ burn-block-height (* rental-days u144))))
      (if (and (get available equip) (> rental-days u0))
        (begin
          (map-set rentals { id: new-rental-id } {
            equipment-id: equipment-id,
            renter: tx-sender,
            rental-start: burn-block-height,
            rental-end: end-block,
            total-cost: cost,
            active: true
          })
          (map-set equipment-availability { equipment-id: equipment-id } {
            rented-until: end-block
          })
          (map-set equipment { id: equipment-id } (merge equip { available: false }))
          (var-set next-rental-id (+ new-rental-id u1))
          (ok new-rental-id)
        )
        (err ERR-ALREADY-RENTED)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (return-equipment (rental-id uint))
  (match (map-get? rentals { id: rental-id })
    rental (if (get active rental)
      (let ((equip-id (get equipment-id rental)))
        (map-set rentals { id: rental-id } (merge rental { active: false }))
        (match (map-get? equipment { id: equip-id })
          equip (begin
            (map-set equipment { id: equip-id } (merge equip { available: true }))
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-RENTAL-ACTIVE)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-equipment-rate (equipment-id uint) (new-daily-rate uint))
  (match (map-get? equipment { id: equipment-id })
    equip (if (is-eq (get owner equip) tx-sender)
      (begin
        (map-set equipment { id: equipment-id } (merge equip { daily-rate: new-daily-rate }))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (delete-equipment (equipment-id uint))
  (match (map-get? equipment { id: equipment-id })
    equip (if (is-eq (get owner equip) tx-sender)
      (if (get available equip)
        (begin
          (map-delete equipment { id: equipment-id })
          (ok true)
        )
        (err ERR-RENTAL-ACTIVE)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)
