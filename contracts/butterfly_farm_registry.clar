;; title: butterfly_farm_registry
;; version: 1.0.0
;; summary: Smart contract for Butterfly Farm Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-FARM-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-farms uint u0)
(define-data-var registry-fee uint u1000000)

(define-map farms
  { farm-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    species-count: uint,
    certification: bool,
    created-at: uint,
    active: bool
  }
)

(define-map farm-owners
  { owner: principal }
  { farm-ids: (list 20 uint) }
)

(define-map butterfly-species
  { farm-id: uint, species-id: uint }
  {
    name: (string-ascii 50),
    population: uint,
    habitat-type: (string-ascii 50),
    last-updated: uint
  }
)

(define-read-only (get-total-farms)
  (var-get total-farms)
)

(define-read-only (get-farm (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-species (farm-id uint) (species-id uint))
  (map-get? butterfly-species { farm-id: farm-id, species-id: species-id })
)

(define-public (register-farm (name (string-ascii 100)) (location (string-ascii 200)))
  (let
    (
      (new-farm-id (+ (var-get total-farms) u1))
    )
    (map-set farms
      { farm-id: new-farm-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        species-count: u0,
        certification: false,
        created-at: burn-block-height,
        active: true
      }
    )
    (var-set total-farms new-farm-id)
    (ok new-farm-id)
  )
)

(define-public (add-butterfly-species (farm-id uint) (species-id uint) (species-name (string-ascii 50)) (population uint) (habitat (string-ascii 50)))
  (let
    (
      (farm (map-get? farms { farm-id: farm-id }))
    )
    (match farm
      farm-data
      (if (is-eq (get owner farm-data) tx-sender)
        (begin
          (map-set butterfly-species
            { farm-id: farm-id, species-id: species-id }
            {
              name: species-name,
              population: population,
              habitat-type: habitat,
              last-updated: burn-block-height
            }
          )
          (map-set farms
            { farm-id: farm-id }
            (merge farm-data { species-count: (+ (get species-count farm-data) u1) })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-population (farm-id uint) (species-id uint) (new-population uint))
  (let
    (
      (farm (map-get? farms { farm-id: farm-id }))
      (species (map-get? butterfly-species { farm-id: farm-id, species-id: species-id }))
    )
    (match farm
      farm-data
      (if (is-eq (get owner farm-data) tx-sender)
        (match species
          species-data
          (begin
            (map-set butterfly-species
              { farm-id: farm-id, species-id: species-id }
              (merge species-data { population: new-population, last-updated: burn-block-height })
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (certify-farm (farm-id uint))
  (let
    (
      (farm (map-get? farms { farm-id: farm-id }))
    )
    (if (is-eq tx-sender CONTRACT-OWNER)
      (match farm
        farm-data
        (begin
          (map-set farms
            { farm-id: farm-id }
            (merge farm-data { certification: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (deactivate-farm (farm-id uint))
  (let
    (
      (farm (map-get? farms { farm-id: farm-id }))
    )
    (match farm
      farm-data
      (if (is-eq (get owner farm-data) tx-sender)
        (begin
          (map-set farms
            { farm-id: farm-id }
            (merge farm-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
