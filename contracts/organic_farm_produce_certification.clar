;; title: organic_farm_produce_certification
;; version: 1.0.0
;; summary: Smart contract for Organic Farm Produce Certification

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-EXPIRED (err u104))
(define-constant ERR-INVALID-EXPIRY (err u105))

(define-data-var next-farm-id uint u0)
(define-data-var next-batch-id uint u0)
(define-data-var certification-expiry-blocks uint u52560)

(define-map farms
  { farm-id: uint }
  {
    owner: principal,
    name: (string-ascii 128),
    location: (string-ascii 256),
    certified: bool,
    certification-date: uint,
    certification-expiry: uint,
    inspector: principal
  }
)

(define-map farm-produce-batches
  { batch-id: uint }
  {
    farm-id: uint,
    produce-type: (string-ascii 64),
    quantity: uint,
    harvest-date: uint,
    certification-status: (string-ascii 32),
    batch-notes: (string-ascii 512),
    created-at: uint
  }
)

(define-map certifications
  { farm-id: uint }
  {
    certified: bool,
    certification-level: (string-ascii 32),
    valid-until: uint,
    inspector-notes: (string-ascii 512)
  }
)

(define-map inspectors
  { inspector: principal }
  {
    name: (string-ascii 128),
    approved: bool,
    join-date: uint
  }
)

(define-read-only (get-farm (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-batch (batch-id uint))
  (map-get? farm-produce-batches { batch-id: batch-id })
)

(define-read-only (get-certification (farm-id uint))
  (map-get? certifications { farm-id: farm-id })
)

(define-read-only (is-farm-certified (farm-id uint))
  (match (map-get? farms { farm-id: farm-id })
    farm-data (and
      (get certified farm-data)
      (< burn-block-height (get certification-expiry farm-data))
    )
    false
  )
)

(define-read-only (get-inspector (inspector principal))
  (map-get? inspectors { inspector: inspector })
)

(define-public (register-farm (name (string-ascii 128)) (location (string-ascii 256)))
  (let ((farm-id (var-get next-farm-id)))
    (map-set farms
      { farm-id: farm-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        certified: false,
        certification-date: u0,
        certification-expiry: u0,
        inspector: (as-contract tx-sender)
      }
    )
    (var-set next-farm-id (+ farm-id u1))
    (ok farm-id)
  )
)

(define-public (certify-farm (farm-id uint) (certification-level (string-ascii 32)) (inspector-notes (string-ascii 512)))
  (let ((expiry-block (+ burn-block-height (var-get certification-expiry-blocks))))
    (if (is-eq (get-caller-role farm-id) u2)
      (match (map-get? farms { farm-id: farm-id })
        farm-data (begin
          (map-set farms
            { farm-id: farm-id }
            (merge farm-data {
              certified: true,
              certification-date: burn-block-height,
              certification-expiry: expiry-block,
              inspector: tx-sender
            })
          )
          (map-set certifications
            { farm-id: farm-id }
            {
              certified: true,
              certification-level: certification-level,
              valid-until: expiry-block,
              inspector-notes: inspector-notes
            }
          )
          (ok true)
        )
        ERR-NOT-FOUND
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (register-produce-batch (farm-id uint) (produce-type (string-ascii 64)) (quantity uint) (batch-notes (string-ascii 512)))
  (match (map-get? farms { farm-id: farm-id })
    farm-data (if (is-eq (get owner farm-data) tx-sender)
      (let ((batch-id (var-get next-batch-id)))
        (if (< burn-block-height (get certification-expiry farm-data))
          (begin
            (map-set farm-produce-batches
              { batch-id: batch-id }
              {
                farm-id: farm-id,
                produce-type: produce-type,
                quantity: quantity,
                harvest-date: burn-block-height,
                certification-status: "pending",
                batch-notes: batch-notes,
                created-at: burn-block-height
              }
            )
            (var-set next-batch-id (+ batch-id u1))
            (ok batch-id)
          )
          ERR-EXPIRED
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (approve-produce-batch (batch-id uint))
  (match (map-get? farm-produce-batches { batch-id: batch-id })
    batch-data (if (is-eq (get-caller-role (get farm-id batch-data)) u2)
      (begin
        (map-set farm-produce-batches
          { batch-id: batch-id }
          (merge batch-data { certification-status: "certified" })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (register-inspector (name (string-ascii 128)))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-set inspectors
        { inspector: tx-sender }
        {
          name: name,
          approved: true,
          join-date: burn-block-height
        }
      )
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (revoke-farm-certification (farm-id uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (match (map-get? farms { farm-id: farm-id })
      farm-data (begin
        (map-set farms
          { farm-id: farm-id }
          (merge farm-data { certified: false, certification-expiry: u0 })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)

(define-private (get-caller-role (farm-id uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    u1
    (if (is-some (map-get? inspectors { inspector: tx-sender }))
      u2
      u0
    )
  )
)
