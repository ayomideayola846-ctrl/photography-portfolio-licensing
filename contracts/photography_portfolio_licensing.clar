;; title: photography_portfolio_licensing
;; version: 1.0.0
;; summary: Smart contract for Photography Portfolio Licensing

(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-ALREADY-EXISTS (err u3))
(define-constant ERR-INVALID-TERMS (err u4))
(define-constant ERR-INSUFFICIENT-FUNDS (err u5))
(define-constant ERR-LICENSE-EXPIRED (err u6))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant LICENSE-DURATION u52560)

(define-map photographers
  { photographer-id: principal }
  {
    name: (string-ascii 256),
    portfolio-hash: (buff 32),
    registration-block: uint,
    total-licenses: uint,
    verified: bool
  }
)

(define-map portfolio-images
  { image-id: (buff 32), photographer: principal }
  {
    title: (string-ascii 256),
    description: (string-ascii 512),
    creation-block: uint,
    royalty-percentage: uint,
    available-for-license: bool
  }
)

(define-map licenses
  { license-id: (buff 32) }
  {
    image-id: (buff 32),
    photographer: principal,
    licensee: principal,
    license-type: (string-ascii 64),
    price: uint,
    issued-block: uint,
    expiration-block: uint,
    commercial-use: bool,
    active: bool
  }
)

(define-map license-royalties
  { license-id: (buff 32) }
  {
    total-paid: uint,
    last-payment-block: uint,
    earned: uint
  }
)

(define-data-var next-license-id uint u0)
(define-data-var platform-fee-percentage uint u5)
(define-data-var total-photographers uint u0)

(define-public (register-photographer (name (string-ascii 256)) (portfolio-hash (buff 32)))
  (let ((photographer tx-sender))
    (if (is-some (map-get? photographers { photographer-id: photographer }))
      ERR-ALREADY-EXISTS
      (begin
        (map-set photographers
          { photographer-id: photographer }
          {
            name: name,
            portfolio-hash: portfolio-hash,
            registration-block: burn-block-height,
            total-licenses: u0,
            verified: false
          }
        )
        (var-set total-photographers (+ (var-get total-photographers) u1))
        (ok true)
      )
    )
  )
)

(define-public (add-image-to-portfolio
  (image-id (buff 32))
  (title (string-ascii 256))
  (description (string-ascii 512))
  (royalty-percentage uint)
)
  (let ((photographer tx-sender))
    (if (is-none (map-get? photographers { photographer-id: photographer }))
      ERR-UNAUTHORIZED
      (if (> royalty-percentage u100)
        ERR-INVALID-TERMS
        (begin
          (map-set portfolio-images
            { image-id: image-id, photographer: photographer }
            {
              title: title,
              description: description,
              creation-block: burn-block-height,
              royalty-percentage: royalty-percentage,
              available-for-license: true
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (create-license
  (image-id (buff 32))
  (photographer principal)
  (license-type (string-ascii 64))
  (price uint)
  (commercial-use bool)
)
  (let (
    (license-id (sha256 image-id))
    (current-id (var-get next-license-id))
  )
    (if (is-none (map-get? portfolio-images { image-id: image-id, photographer: photographer }))
      ERR-NOT-FOUND
      (if (not (get available-for-license (unwrap! (map-get? portfolio-images { image-id: image-id, photographer: photographer }) ERR-NOT-FOUND)))
        ERR-INVALID-TERMS
        (begin
          (map-set licenses
            { license-id: license-id }
            {
              image-id: image-id,
              photographer: photographer,
              licensee: tx-sender,
              license-type: license-type,
              price: price,
              issued-block: burn-block-height,
              expiration-block: (+ burn-block-height LICENSE-DURATION),
              commercial-use: commercial-use,
              active: true
            }
          )
          (map-set license-royalties
            { license-id: license-id }
            {
              total-paid: u0,
              last-payment-block: burn-block-height,
              earned: u0
            }
          )
          (var-set next-license-id (+ current-id u1))
          (ok license-id)
        )
      )
    )
  )
)

(define-public (purchase-license (license-id (buff 32)) (amount uint))
  (let (
    (license (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-FOUND))
    (royalties (unwrap! (map-get? license-royalties { license-id: license-id }) ERR-NOT-FOUND))
  )
    (if (not (get active license))
      ERR-LICENSE-EXPIRED
      (if (>= (get expiration-block license) burn-block-height)
        ERR-LICENSE-EXPIRED
        (if (not (is-eq amount (get price license)))
          ERR-INSUFFICIENT-FUNDS
          (begin
            (map-set licenses
              { license-id: license-id }
              (merge license { active: false })
            )
            (map-set license-royalties
              { license-id: license-id }
              {
                total-paid: (+ (get total-paid royalties) amount),
                last-payment-block: burn-block-height,
                earned: (get earned royalties)
              }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (withdraw-royalties (license-id (buff 32)))
  (let (
    (license (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-FOUND))
    (royalties (unwrap! (map-get? license-royalties { license-id: license-id }) ERR-NOT-FOUND))
  )
    (if (not (is-eq tx-sender (get photographer license)))
      ERR-UNAUTHORIZED
      (begin
        (map-set license-royalties
          { license-id: license-id }
          {
            total-paid: (get total-paid royalties),
            last-payment-block: burn-block-height,
            earned: u0
          }
        )
        (ok (get total-paid royalties))
      )
    )
  )
)

(define-read-only (get-photographer-info (photographer principal))
  (map-get? photographers { photographer-id: photographer })
)

(define-read-only (get-image-info (image-id (buff 32)) (photographer principal))
  (map-get? portfolio-images { image-id: image-id, photographer: photographer })
)

(define-read-only (get-license-info (license-id (buff 32)))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-license-royalties (license-id (buff 32)))
  (map-get? license-royalties { license-id: license-id })
)

(define-read-only (is-license-valid (license-id (buff 32)))
  (match (map-get? licenses { license-id: license-id })
    license (and (get active license) (> (get expiration-block license) burn-block-height))
    false
  )
)
