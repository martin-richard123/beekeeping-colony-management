;; Beekeeping Colony Management Smart Contract
;; Manages hive health tracking, honey production, queen status, and disease monitoring

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-HIVE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-HEALTH-STATUS (err u102))
(define-constant ERR-QUEEN-ALREADY-HEALTHY (err u103))
(define-constant ERR-INVALID-PRODUCTION (err u104))

;; Disease status constants
(define-constant DISEASE-NONE u0)
(define-constant DISEASE-VARROA u1)
(define-constant DISEASE-NOSEMA u2)
(define-constant DISEASE-AFB u3)

;; Health status constants
(define-constant HEALTH-EXCELLENT u5)
(define-constant HEALTH-GOOD u4)
(define-constant HEALTH-FAIR u3)
(define-constant HEALTH-POOR u2)
(define-constant HEALTH-CRITICAL u1)

;; Data Variables
(define-data-var next-hive-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Data Maps
(define-map hives
  { hive-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    health-status: uint,
    honey-production-kg: uint,
    queen-status: bool,
    disease-status: uint,
    last-inspection: uint,
    created-at: uint
  }
)

(define-map hive-owners
  { owner: principal }
  { hive-count: uint }
)

(define-map honey-harvests
  { hive-id: uint, harvest-date: uint }
  { amount-kg: uint, quality-grade: uint }
)

;; Private Functions
(define-private (is-valid-health-status (status uint))
  (and (>= status HEALTH-CRITICAL) (<= status HEALTH-EXCELLENT))
)

(define-private (is-valid-disease-status (disease uint))
  (<= disease DISEASE-AFB)
)

;; Public Functions
(define-public (register-hive (location (string-ascii 100)))
  (let
    (
      (hive-id (var-get next-hive-id))
      (owner tx-sender)
    )
    (map-set hives
      { hive-id: hive-id }
      {
        owner: owner,
        location: location,
        health-status: HEALTH-GOOD,
        honey-production-kg: u0,
        queen-status: true,
        disease-status: DISEASE-NONE,
        last-inspection: burn-block-height,
        created-at: burn-block-height
      }
    )
    (map-set hive-owners
      { owner: owner }
      { hive-count: (+ (get-hive-count owner) u1) }
    )
    (var-set next-hive-id (+ hive-id u1))
    (ok hive-id)
  )
)

(define-public (update-hive-health (hive-id uint) (health-status uint) (disease-status uint))
  (let
    (
      (hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR-HIVE-NOT-FOUND))
    )
    (if (is-eq (get owner hive-data) tx-sender)
      (if (and (is-valid-health-status health-status) (is-valid-disease-status disease-status))
        (begin
          (map-set hives
            { hive-id: hive-id }
            (merge hive-data {
              health-status: health-status,
              disease-status: disease-status,
              last-inspection: burn-block-height
            })
          )
          (ok true)
        )
        ERR-INVALID-HEALTH-STATUS
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (replace-queen (hive-id uint))
  (let
    (
      (hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR-HIVE-NOT-FOUND))
    )
    (if (is-eq (get owner hive-data) tx-sender)
      (if (get queen-status hive-data)
        ERR-QUEEN-ALREADY-HEALTHY
        (begin
          (map-set hives
            { hive-id: hive-id }
            (merge hive-data {
              queen-status: true,
              health-status: HEALTH-GOOD,
              last-inspection: burn-block-height
            })
          )
          (ok true)
        )
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (record-honey-production (hive-id uint) (amount-kg uint))
  (let
    (
      (hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR-HIVE-NOT-FOUND))
    )
    (if (is-eq (get owner hive-data) tx-sender)
      (if (> amount-kg u0)
        (begin
          (map-set hives
            { hive-id: hive-id }
            (merge hive-data {
              honey-production-kg: (+ (get honey-production-kg hive-data) amount-kg),
              last-inspection: burn-block-height
            })
          )
          (map-set honey-harvests
            { hive-id: hive-id, harvest-date: burn-block-height }
            { amount-kg: amount-kg, quality-grade: (get health-status hive-data) }
          )
          (ok true)
        )
        ERR-INVALID-PRODUCTION
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (treat-disease (hive-id uint) (treatment-type uint))
  (let
    (
      (hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR-HIVE-NOT-FOUND))
    )
    (if (is-eq (get owner hive-data) tx-sender)
      (begin
        (map-set hives
          { hive-id: hive-id }
          (merge hive-data {
            disease-status: DISEASE-NONE,
            health-status: (if (< (get health-status hive-data) HEALTH-GOOD) 
                             (+ (get health-status hive-data) u1)
                             (get health-status hive-data)),
            last-inspection: burn-block-height
          })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

;; Read-only Functions
(define-read-only (get-hive-info (hive-id uint))
  (map-get? hives { hive-id: hive-id })
)

(define-read-only (get-hive-count (owner principal))
  (default-to u0 (get hive-count (map-get? hive-owners { owner: owner })))
)

(define-read-only (get-harvest-record (hive-id uint) (harvest-date uint))
  (map-get? honey-harvests { hive-id: hive-id, harvest-date: harvest-date })
)

(define-read-only (get-next-hive-id)
  (var-get next-hive-id)
)

(define-read-only (is-hive-healthy (hive-id uint))
  (match (map-get? hives { hive-id: hive-id })
    hive-data (and (>= (get health-status hive-data) HEALTH-FAIR)
                   (is-eq (get disease-status hive-data) DISEASE-NONE)
                   (get queen-status hive-data))
    false
  )
)
