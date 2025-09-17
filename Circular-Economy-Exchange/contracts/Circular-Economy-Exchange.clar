;; Circular Economy Exchange Smart Contract
;; Platform for trading recycled materials and upcycled goods

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_LISTING_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_INVALID_PRICE (err u103))
(define-constant ERR_LISTING_ALREADY_SOLD (err u104))
(define-constant ERR_CANNOT_BUY_OWN_LISTING (err u105))
(define-constant ERR_INVALID_QUANTITY (err u106))
(define-constant ERR_USER_NOT_FOUND (err u107))
(define-constant ERR_ALREADY_REGISTERED (err u108))

;; Data Variables
(define-data-var next-listing-id uint u1)
(define-data-var platform-fee uint u250) ;; 2.5% in basis points

;; Material Categories
(define-constant CATEGORY_PLASTIC u1)
(define-constant CATEGORY_METAL u2)
(define-constant CATEGORY_TEXTILE u3)
(define-constant CATEGORY_ELECTRONIC u4)
(define-constant CATEGORY_ORGANIC u5)
(define-constant CATEGORY_UPCYCLED u6)

;; User Profile Structure
(define-map users
  principal
  {
    name: (string-ascii 50),
    reputation-score: uint,
    total-trades: uint,
    is-verified: bool,
    registration-block: uint
  }
)

;; Material Listing Structure
(define-map listings
  uint
  {
    seller: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    category: uint,
    material-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    price-per-unit: uint,
    total-price: uint,
    is-recyclable: bool,
    sustainability-score: uint,
    location: (string-ascii 100),
    is-active: bool,
    created-at: uint,
    updated-at: uint
  }
)

;; Transaction History
(define-map transactions
  uint
  {
    listing-id: uint,
    buyer: principal,
    seller: principal,
    quantity: uint,
    total-amount: uint,
    platform-fee: uint,
    timestamp: uint,
    status: (string-ascii 20)
  }
)

(define-data-var next-transaction-id uint u1)

;; Material Certifications
(define-map certifications
  uint
  {
    listing-id: uint,
    certification-type: (string-ascii 50),
    issuer: (string-ascii 100),
    valid-until: uint,
    verified: bool
  }
)

(define-data-var next-cert-id uint u1)

;; Escrow for secure transactions
(define-map escrow
  uint
  {
    buyer: principal,
    seller: principal,
    amount: uint,
    listing-id: uint,
    created-at: uint,
    is-released: bool
  }
)

(define-data-var next-escrow-id uint u1)

;; Public Functions

;; User Registration
(define-public (register-user (name (string-ascii 50)))
  (let ((user-exists (map-get? users tx-sender)))
    (if (is-some user-exists)
        ERR_ALREADY_REGISTERED
        (begin
          (map-set users tx-sender
            {
              name: name,
              reputation-score: u100,
              total-trades: u0,
              is-verified: false,
              registration-block: block-height
            })
          (ok true)))))

;; Create Material Listing
(define-public (create-listing 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (category uint)
  (material-type (string-ascii 50))
  (quantity uint)
  (unit (string-ascii 20))
  (price-per-unit uint)
  (is-recyclable bool)
  (sustainability-score uint)
  (location (string-ascii 100)))
  (let ((listing-id (var-get next-listing-id))
        (total-price (* quantity price-per-unit)))
    (if (and (> quantity u0) (> price-per-unit u0))
        (begin
          (map-set listings listing-id
            {
              seller: tx-sender,
              title: title,
              description: description,
              category: category,
              material-type: material-type,
              quantity: quantity,
              unit: unit,
              price-per-unit: price-per-unit,
              total-price: total-price,
              is-recyclable: is-recyclable,
              sustainability-score: sustainability-score,
              location: location,
              is-active: true,
              created-at: block-height,
              updated-at: block-height
            })
          (var-set next-listing-id (+ listing-id u1))
          (ok listing-id))
        ERR_INVALID_QUANTITY)))

;; Purchase Material
(define-public (purchase-material (listing-id uint) (quantity uint))
  (let ((listing (unwrap! (map-get? listings listing-id) ERR_LISTING_NOT_FOUND))
        (buyer-profile (unwrap! (map-get? users tx-sender) ERR_USER_NOT_FOUND))
        (seller-profile (unwrap! (map-get? users (get seller listing)) ERR_USER_NOT_FOUND)))
    (if (and 
          (get is-active listing)
          (>= (get quantity listing) quantity)
          (> quantity u0)
          (not (is-eq tx-sender (get seller listing))))
        (let ((total-cost (* (get price-per-unit listing) quantity))
              (platform-fee-amount (/ (* total-cost (var-get platform-fee)) u10000))
              (seller-amount (- total-cost platform-fee-amount))
              (transaction-id (var-get next-transaction-id)))
          (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
          (try! (as-contract (stx-transfer? seller-amount tx-sender (get seller listing))))
          
          ;; Update listing quantity
          (map-set listings listing-id
            (merge listing {
              quantity: (- (get quantity listing) quantity),
              is-active: (> (- (get quantity listing) quantity) u0),
              updated-at: block-height
            }))
          
          ;; Record transaction
          (map-set transactions transaction-id
            {
              listing-id: listing-id,
              buyer: tx-sender,
              seller: (get seller listing),
              quantity: quantity,
              total-amount: total-cost,
              platform-fee: platform-fee-amount,
              timestamp: block-height,
              status: "completed"
            })
          
          ;; Update user profiles
          (map-set users tx-sender
            (merge buyer-profile {
              total-trades: (+ (get total-trades buyer-profile) u1)
            }))
          
          (map-set users (get seller listing)
            (merge seller-profile {
              total-trades: (+ (get total-trades seller-profile) u1),
              reputation-score: (+ (get reputation-score seller-profile) u5)
            }))
          
          (var-set next-transaction-id (+ transaction-id u1))
          (ok transaction-id))
        (if (is-eq tx-sender (get seller listing))
            ERR_CANNOT_BUY_OWN_LISTING
            ERR_INVALID_QUANTITY))))

;; Add Certification to Listing
(define-public (add-certification 
  (listing-id uint)
  (cert-type (string-ascii 50))
  (issuer (string-ascii 100))
  (valid-until uint))
  (let ((listing (unwrap! (map-get? listings listing-id) ERR_LISTING_NOT_FOUND))
        (cert-id (var-get next-cert-id)))
    (if (is-eq tx-sender (get seller listing))
        (begin
          (map-set certifications cert-id
            {
              listing-id: listing-id,
              certification-type: cert-type,
              issuer: issuer,
              valid-until: valid-until,
              verified: false
            })
          (var-set next-cert-id (+ cert-id u1))
          (ok cert-id))
        ERR_NOT_AUTHORIZED)))

;; Create Escrow
(define-public (create-escrow (listing-id uint) (amount uint))
  (let ((listing (unwrap! (map-get? listings listing-id) ERR_LISTING_NOT_FOUND))
        (escrow-id (var-get next-escrow-id)))
    (if (and (get is-active listing) (> amount u0))
        (begin
          (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
          (map-set escrow escrow-id
            {
              buyer: tx-sender,
              seller: (get seller listing),
              amount: amount,
              listing-id: listing-id,
              created-at: block-height,
              is-released: false
            })
          (var-set next-escrow-id (+ escrow-id u1))
          (ok escrow-id))
        ERR_INVALID_PRICE)))

;; Release Escrow
(define-public (release-escrow (escrow-id uint))
  (let ((escrow-data (unwrap! (map-get? escrow escrow-id) ERR_LISTING_NOT_FOUND)))
    (if (and 
          (or (is-eq tx-sender (get buyer escrow-data)) 
              (is-eq tx-sender (get seller escrow-data)))
          (not (get is-released escrow-data)))
        (begin
          (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get seller escrow-data))))
          (map-set escrow escrow-id
            (merge escrow-data { is-released: true }))
          (ok true))
        ERR_NOT_AUTHORIZED)))

;; Update Platform Fee (Admin only)
(define-public (update-platform-fee (new-fee uint))
  (if (is-eq tx-sender CONTRACT_OWNER)
      (begin
        (var-set platform-fee new-fee)
        (ok true))
      ERR_NOT_AUTHORIZED))

;; Read-only Functions

(define-read-only (get-listing (listing-id uint))
  (map-get? listings listing-id))

(define-read-only (get-user-profile (user principal))
  (map-get? users user))

(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions transaction-id))

(define-read-only (get-certification (cert-id uint))
  (map-get? certifications cert-id))

(define-read-only (get-escrow-details (escrow-id uint))
  (map-get? escrow escrow-id))

(define-read-only (get-platform-fee)
  (var-get platform-fee))

(define-read-only (get-next-listing-id)
  (var-get next-listing-id))

;; Contract initialization
(define-private (init)
  (begin
    (var-set next-listing-id u1)
    (var-set next-transaction-id u1)
    (var-set next-cert-id u1)
    (var-set next-escrow-id u1)))

;; Initialize contract on deployment
(init)