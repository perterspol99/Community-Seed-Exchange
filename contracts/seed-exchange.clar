;; Community Seed Exchange Platform
;; A decentralized seed sharing platform with planting coordination and community features

;; Contract Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SEED_NOT_FOUND (err u101))
(define-constant ERR_INVALID_QUANTITY (err u102))
(define-constant ERR_INSUFFICIENT_SEEDS (err u103))
(define-constant ERR_ALREADY_CLAIMED (err u104))
(define-constant ERR_INVALID_SEASON (err u105))
(define-constant ERR_HARVEST_NOT_READY (err u106))
(define-constant ERR_INVALID_RATING (err u107))

;; Data Variables
(define-data-var next-seed-id uint u1)
(define-data-var next-exchange-id uint u1)
(define-data-var platform-fee uint u25) ;; 0.25% fee (25 basis points)

;; Planting seasons (blocks represent approximate months)
(define-constant SPRING-START u2102400) ;; Approximate block for March
(define-constant SUMMER-START u2116800) ;; Approximate block for June
(define-constant FALL-START u2131200) ;; Approximate block for September
(define-constant WINTER-START u2145600) ;; Approximate block for December

;; Data Maps

;; Seed listings with comprehensive details
(define-map seeds
  { seed-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    variety: (string-ascii 64),
    description: (string-ascii 256),
    quantity-available: uint,
    planting-season: (string-ascii 16), ;; "spring", "summer", "fall", "winter"
    days-to-maturity: uint,
    growing-difficulty: uint, ;; 1-5 scale
    organic: bool,
    location-zone: (string-ascii 8), ;; Hardiness zone
    price-per-seed: uint, ;; in microSTX
    created-at: uint,
    is-active: bool
  }
)

;; Growing guides for each seed type
(define-map growing-guides
  { seed-id: uint }
  {
    soil-requirements: (string-ascii 128),
    watering-frequency: (string-ascii 64),
    sunlight-needs: (string-ascii 32), ;; "full", "partial", "shade"
    spacing-inches: uint,
    companion-plants: (string-ascii 128),
    pest-management: (string-ascii 256),
    harvest-indicators: (string-ascii 256)
  }
)

;; Seed exchanges/transactions
(define-map exchanges
  { exchange-id: uint }
  {
    seed-id: uint,
    buyer: principal,
    seller: principal,
    quantity: uint,
    total-price: uint,
    exchange-date: uint,
    status: (string-ascii 16) ;; "pending", "completed", "disputed"
  }
)

;; Harvest reports from community members
(define-map harvest-reports
  { reporter: principal, seed-id: uint }
  {
    harvest-date: uint,
    yield-rating: uint, ;; 1-5 scale
    quality-rating: uint, ;; 1-5 scale
    notes: (string-ascii 256),
    would-recommend: bool,
    actual-days-to-maturity: uint
  }
)

;; User profiles and reputation
(define-map user-profiles
  { user: principal }
  {
    username: (string-ascii 32),
    location-zone: (string-ascii 8),
    seeds-shared: uint,
    seeds-received: uint,
    reputation-score: uint, ;; Based on successful exchanges and reviews
    joined-at: uint
  }
)

;; Seasonal planting calendar coordination
(define-map seasonal-plantings
  { season: (string-ascii 16), zone: (string-ascii 8) }
  {
    recommended-seeds: (list 20 uint),
    planting-window-start: uint,
    planting-window-end: uint,
    frost-dates: (string-ascii 64)
  }
)

;; Helper Functions

;; Get current season based on block height
(define-read-only (get-current-season)
  (let ((current-block burn-block-height))
    (if (and (>= current-block SPRING-START) (< current-block SUMMER-START))
      "spring"
      (if (and (>= current-block SUMMER-START) (< current-block FALL-START))
        "summer"
        (if (and (>= current-block FALL-START) (< current-block WINTER-START))
          "fall"
          "winter"
        )
      )
    )
  )
)

;; Check if it's planting season for a seed
(define-read-only (is-planting-season (seed-id uint))
  (match (map-get? seeds { seed-id: seed-id })
    seed-info (is-eq (get planting-season seed-info) (get-current-season))
    false
  )
)

;; Calculate reputation score based on activity
(define-private (calculate-reputation (seeds-shared uint) (seeds-received uint) (successful-exchanges uint))
  (+ (* seeds-shared u10) (* seeds-received u5) (* successful-exchanges u25))
)

;; Public Functions

;; Create user profile
(define-public (create-profile (username (string-ascii 32)) (location-zone (string-ascii 8)))
  (begin
    (map-set user-profiles
      { user: tx-sender }
      {
        username: username,
        location-zone: location-zone,
        seeds-shared: u0,
        seeds-received: u0,
        reputation-score: u100, ;; Starting reputation
        joined-at: burn-block-height
      }
    )
    (ok true)
  )
)

;; List new seeds for sharing
(define-public (list-seed
    (name (string-ascii 64))
    (variety (string-ascii 64))
    (description (string-ascii 256))
    (quantity-available uint)
    (planting-season (string-ascii 16))
    (days-to-maturity uint)
    (growing-difficulty uint)
    (organic bool)
    (location-zone (string-ascii 8))
    (price-per-seed uint)
  )
  (let ((seed-id (var-get next-seed-id)))
    (begin
      ;; Validate inputs
      (asserts! (> quantity-available u0) ERR_INVALID_QUANTITY)
      (asserts! (<= growing-difficulty u5) ERR_INVALID_RATING)

      ;; Create seed listing
      (map-set seeds
        { seed-id: seed-id }
        {
          owner: tx-sender,
          name: name,
          variety: variety,
          description: description,
          quantity-available: quantity-available,
          planting-season: planting-season,
          days-to-maturity: days-to-maturity,
          growing-difficulty: growing-difficulty,
          organic: organic,
          location-zone: location-zone,
          price-per-seed: price-per-seed,
          created-at: burn-block-height,
          is-active: true
        }
      )

      ;; Update user stats
      (match (map-get? user-profiles { user: tx-sender })
        profile (map-set user-profiles
          { user: tx-sender }
          (merge profile { seeds-shared: (+ (get seeds-shared profile) u1) })
        )
        ;; Create basic profile if doesn't exist
        (map-set user-profiles
          { user: tx-sender }
          {
            username: "Anonymous",
            location-zone: location-zone,
            seeds-shared: u1,
            seeds-received: u0,
            reputation-score: u100,
            joined-at: burn-block-height
          }
        )
      )

      ;; Increment seed ID counter
      (var-set next-seed-id (+ seed-id u1))
      (ok seed-id)
    )
  )
)

;; Add growing guide for a seed
(define-public (add-growing-guide
    (seed-id uint)
    (soil-requirements (string-ascii 128))
    (watering-frequency (string-ascii 64))
    (sunlight-needs (string-ascii 32))
    (spacing-inches uint)
    (companion-plants (string-ascii 128))
    (pest-management (string-ascii 256))
    (harvest-indicators (string-ascii 256))
  )
  (let ((seed-info (unwrap! (map-get? seeds { seed-id: seed-id }) ERR_SEED_NOT_FOUND)))
    (begin
      ;; Only seed owner or contract owner can add guides
      (asserts! (or (is-eq tx-sender (get owner seed-info)) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)

      (map-set growing-guides
        { seed-id: seed-id }
        {
          soil-requirements: soil-requirements,
          watering-frequency: watering-frequency,
          sunlight-needs: sunlight-needs,
          spacing-inches: spacing-inches,
          companion-plants: companion-plants,
          pest-management: pest-management,
          harvest-indicators: harvest-indicators
        }
      )
      (ok true)
    )
  )
)

;; Request seed exchange
(define-public (request-seed-exchange (seed-id uint) (quantity uint))
  (let (
    (seed-info (unwrap! (map-get? seeds { seed-id: seed-id }) ERR_SEED_NOT_FOUND))
    (exchange-id (var-get next-exchange-id))
    (total-price (* quantity (get price-per-seed seed-info)))
    (fee (/ (* total-price (var-get platform-fee)) u10000))
  )
    (begin
      ;; Validate exchange
      (asserts! (get is-active seed-info) ERR_SEED_NOT_FOUND)
      (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
      (asserts! (<= quantity (get quantity-available seed-info)) ERR_INSUFFICIENT_SEEDS)
      (asserts! (not (is-eq tx-sender (get owner seed-info))) ERR_UNAUTHORIZED)

      ;; Transfer payment to seller (minus platform fee)
      (if (> total-price u0)
        (begin
          (try! (stx-transfer? (- total-price fee) tx-sender (get owner seed-info)))
          (if (> fee u0)
            (try! (stx-transfer? fee tx-sender CONTRACT_OWNER))
            true
          )
        )
        true
      )

      ;; Create exchange record
      (map-set exchanges
        { exchange-id: exchange-id }
        {
          seed-id: seed-id,
          buyer: tx-sender,
          seller: (get owner seed-info),
          quantity: quantity,
          total-price: total-price,
          exchange-date: burn-block-height,
          status: "completed"
        }
      )

      ;; Update seed availability
      (map-set seeds
        { seed-id: seed-id }
        (merge seed-info { quantity-available: (- (get quantity-available seed-info) quantity) })
      )

      ;; Update user stats
      (match (map-get? user-profiles { user: tx-sender })
        buyer-profile (map-set user-profiles
          { user: tx-sender }
          (merge buyer-profile {
            seeds-received: (+ (get seeds-received buyer-profile) quantity),
            reputation-score: (+ (get reputation-score buyer-profile) u10)
          })
        )
        true
      )

      (var-set next-exchange-id (+ exchange-id u1))
      (ok exchange-id)
    )
  )
)

;; Submit harvest report
(define-public (submit-harvest-report
    (seed-id uint)
    (yield-rating uint)
    (quality-rating uint)
    (notes (string-ascii 256))
    (would-recommend bool)
    (actual-days-to-maturity uint)
  )
  (begin
    ;; Validate ratings
    (asserts! (<= yield-rating u5) ERR_INVALID_RATING)
    (asserts! (<= quality-rating u5) ERR_INVALID_RATING)
    (asserts! (> yield-rating u0) ERR_INVALID_RATING)
    (asserts! (> quality-rating u0) ERR_INVALID_RATING)

    ;; Verify seed exists
    (unwrap! (map-get? seeds { seed-id: seed-id }) ERR_SEED_NOT_FOUND)

    ;; Submit report
    (map-set harvest-reports
      { reporter: tx-sender, seed-id: seed-id }
      {
        harvest-date: burn-block-height,
        yield-rating: yield-rating,
        quality-rating: quality-rating,
        notes: notes,
        would-recommend: would-recommend,
        actual-days-to-maturity: actual-days-to-maturity
      }
    )

    ;; Reward reporter with reputation boost
    (match (map-get? user-profiles { user: tx-sender })
      profile (map-set user-profiles
        { user: tx-sender }
        (merge profile { reputation-score: (+ (get reputation-score profile) u15) })
      )
      true
    )

    (ok true)
  )
)

;; Update seed availability
(define-public (update-seed-quantity (seed-id uint) (new-quantity uint))
  (let ((seed-info (unwrap! (map-get? seeds { seed-id: seed-id }) ERR_SEED_NOT_FOUND)))
    (begin
      (asserts! (is-eq tx-sender (get owner seed-info)) ERR_UNAUTHORIZED)
      (map-set seeds
        { seed-id: seed-id }
        (merge seed-info { quantity-available: new-quantity })
      )
      (ok true)
    )
  )
)

;; Deactivate seed listing
(define-public (deactivate-seed (seed-id uint))
  (let ((seed-info (unwrap! (map-get? seeds { seed-id: seed-id }) ERR_SEED_NOT_FOUND)))
    (begin
      (asserts! (is-eq tx-sender (get owner seed-info)) ERR_UNAUTHORIZED)
      (map-set seeds
        { seed-id: seed-id }
        (merge seed-info { is-active: false })
      )
      (ok true)
    )
  )
)

;; Read-only Functions

;; Get seed details
(define-read-only (get-seed (seed-id uint))
  (map-get? seeds { seed-id: seed-id })
)

;; Get growing guide
(define-read-only (get-growing-guide (seed-id uint))
  (map-get? growing-guides { seed-id: seed-id })
)

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

;; Get exchange details
(define-read-only (get-exchange (exchange-id uint))
  (map-get? exchanges { exchange-id: exchange-id })
)

;; Get harvest report
(define-read-only (get-harvest-report (reporter principal) (seed-id uint))
  (map-get? harvest-reports { reporter: reporter, seed-id: seed-id })
)

;; Get seasonal planting info
(define-read-only (get-seasonal-plantings (season (string-ascii 16)) (zone (string-ascii 8)))
  (map-get? seasonal-plantings { season: season, zone: zone })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-seeds: (- (var-get next-seed-id) u1),
    total-exchanges: (- (var-get next-exchange-id) u1),
    current-season: (get-current-season),
    platform-fee: (var-get platform-fee)
  }
)

;; Check if user has exchanged specific seed
(define-read-only (has-user-exchanged-seed (user principal) (seed-id uint))
  (is-some (map-get? harvest-reports { reporter: user, seed-id: seed-id }))
)

;; Administrative Functions (Contract Owner Only)

;; Update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee u1000) ERR_INVALID_QUANTITY) ;; Max 10% fee
    (var-set platform-fee new-fee)
    (ok true)
  )
)

;; Add seasonal planting recommendations
(define-public (set-seasonal-plantings
    (season (string-ascii 16))
    (zone (string-ascii 8))
    (recommended-seeds (list 20 uint))
    (planting-window-start uint)
    (planting-window-end uint)
    (frost-dates (string-ascii 64))
  )
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set seasonal-plantings
      { season: season, zone: zone }
      {
        recommended-seeds: recommended-seeds,
        planting-window-start: planting-window-start,
        planting-window-end: planting-window-end,
        frost-dates: frost-dates
      }
    )
    (ok true)
  )
)
