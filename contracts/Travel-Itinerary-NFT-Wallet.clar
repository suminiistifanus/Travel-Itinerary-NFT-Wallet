(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-listing-expired (err u102))
(define-constant err-price-zero (err u103))
(define-constant err-already-listed (err u104))
(define-constant err-not-listed (err u105))

(define-non-fungible-token travel-nft uint)

(define-map token-uri
    { token-id: uint }
    { uri: (string-utf8 256) }
)
(define-map token-metadata
    { token-id: uint }
    {
        booking-type: (string-utf8 32),
        location: (string-utf8 64),
        date: uint,
        expiry: uint,
        price: uint,
    }
)

(define-map market-listings
    { token-id: uint }
    {
        price: uint,
        seller: principal,
        expires: uint,
    }
)

(define-data-var last-token-id uint u0)

(define-read-only (get-last-token-id)
    (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
    (ok (get uri (map-get? token-uri { token-id: token-id })))
)

(define-read-only (get-owner (token-id uint))
    (ok (nft-get-owner? travel-nft token-id))
)

(define-read-only (get-token-metadata (token-id uint))
    (ok (map-get? token-metadata { token-id: token-id }))
)

(define-read-only (get-listing (token-id uint))
    (ok (map-get? market-listings { token-id: token-id }))
)

(define-public (mint
        (recipient principal)
        (uri (string-utf8 256))
        (booking-type (string-utf8 32))
        (location (string-utf8 64))
        (date uint)
        (expiry uint)
        (price uint)
    )
    (let ((token-id (+ (var-get last-token-id) u1)))
        (try! (nft-mint? travel-nft token-id recipient))
        (map-set token-uri { token-id: token-id } { uri: uri })
        (map-set token-metadata { token-id: token-id } {
            booking-type: booking-type,
            location: location,
            date: date,
            expiry: expiry,
            price: price,
        })
        (var-set last-token-id token-id)
        (ok token-id)
    )
)

(define-public (transfer
        (token-id uint)
        (sender principal)
        (recipient principal)
    )
    (begin
        (try! (nft-transfer? travel-nft token-id sender recipient))
        (map-delete market-listings { token-id: token-id })
        (ok true)
    )
)

(define-public (list-token
        (token-id uint)
        (price uint)
        (expires uint)
    )
    (let ((owner (unwrap! (nft-get-owner? travel-nft token-id) err-not-token-owner)))
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (asserts! (> price u0) err-price-zero)
        (asserts! (is-none (map-get? market-listings { token-id: token-id }))
            err-already-listed
        )
        (map-set market-listings { token-id: token-id } {
            price: price,
            seller: tx-sender,
            expires: expires,
        })
        (ok true)
    )
)

(define-public (unlist-token (token-id uint))
    (let ((listing (unwrap! (map-get? market-listings { token-id: token-id }) err-not-listed)))
        (asserts! (is-eq tx-sender (get seller listing)) err-not-token-owner)
        (map-delete market-listings { token-id: token-id })
        (ok true)
    )
)

(define-public (buy-token (token-id uint))
    (let (
            (listing (unwrap! (map-get? market-listings { token-id: token-id })
                err-not-listed
            ))
            (price (get price listing))
            (seller (get seller listing))
            (expires (get expires listing))
        )
        (asserts! (< burn-block-height expires) err-listing-expired)
        (try! (stx-transfer? price tx-sender seller))
        (try! (nft-transfer? travel-nft token-id seller tx-sender))
        (map-delete market-listings { token-id: token-id })
        (ok true)
    )
)

(define-constant err-booking-expired (err u106))
(define-constant err-booking-used (err u107))
(define-constant err-invalid-status (err u108))

(define-map booking-status
    { token-id: uint }
    {
        status: (string-utf8 16),
        used-date: (optional uint),
        validator: (optional principal),
    }
)

(define-read-only (get-booking-status (token-id uint))
    (ok (map-get? booking-status { token-id: token-id }))
)

(define-read-only (is-booking-valid (token-id uint))
    (let (
            (metadata (unwrap! (map-get? token-metadata { token-id: token-id }) (ok false)))
            (status (map-get? booking-status { token-id: token-id }))
        )
        (if (is-some status)
            (let ((booking-status-data (unwrap-panic status)))
                (ok (and
                    (< burn-block-height (get expiry metadata))
                    (is-eq (get status booking-status-data) u"active")
                ))
            )
            (ok (< burn-block-height (get expiry metadata)))
        )
    )
)

(define-public (validate-booking (token-id uint))
    (let (
            (owner (unwrap! (nft-get-owner? travel-nft token-id) err-not-token-owner))
            (metadata (unwrap! (map-get? token-metadata { token-id: token-id })
                err-not-token-owner
            ))
        )
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (asserts! (< burn-block-height (get expiry metadata)) err-booking-expired)
        (map-set booking-status { token-id: token-id } {
            status: u"used",
            used-date: (some burn-block-height),
            validator: (some tx-sender),
        })
        (ok true)
    )
)

(define-public (transfer-with-validation
        (token-id uint)
        (sender principal)
        (recipient principal)
    )
    (begin
        (asserts! (unwrap! (is-booking-valid token-id) err-booking-expired)
            err-booking-expired
        )
        (try! (nft-transfer? travel-nft token-id sender recipient))
        (map-delete market-listings { token-id: token-id })
        (ok true)
    )
)

(define-public (mint-with-status
        (recipient principal)
        (uri (string-utf8 256))
        (booking-type (string-utf8 32))
        (location (string-utf8 64))
        (date uint)
        (expiry uint)
        (price uint)
    )
    (let ((token-id (+ (var-get last-token-id) u1)))
        (try! (nft-mint? travel-nft token-id recipient))
        (map-set token-uri { token-id: token-id } { uri: uri })
        (map-set token-metadata { token-id: token-id } {
            booking-type: booking-type,
            location: location,
            date: date,
            expiry: expiry,
            price: price,
        })
        (map-set booking-status { token-id: token-id } {
            status: u"active",
            used-date: none,
            validator: none,
        })
        (var-set last-token-id token-id)
        (ok token-id)
    )
)
(define-constant points-per-booking u100)
(define-constant points-per-purchase u50)
(define-constant err-insufficient-points (err u109))

(define-map user-points
    { user: principal }
    {
        points: uint,
        total-bookings: uint,
        total-purchases: uint,
    }
)

(define-map point-rewards
    { reward-id: uint }
    {
        name: (string-utf8 64),
        cost: uint,
        available: uint,
        active: bool,
    }
)

(define-data-var next-reward-id uint u1)

(define-read-only (get-user-points (user principal))
    (ok (map-get? user-points { user: user }))
)

(define-read-only (get-reward (reward-id uint))
    (ok (map-get? point-rewards { reward-id: reward-id }))
)

(define-public (add-reward
        (name (string-utf8 64))
        (cost uint)
        (available uint)
    )
    (let ((reward-id (var-get next-reward-id)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set point-rewards { reward-id: reward-id } {
            name: name,
            cost: cost,
            available: available,
            active: true,
        })
        (var-set next-reward-id (+ reward-id u1))
        (ok reward-id)
    )
)

(define-private (award-points
        (user principal)
        (points uint)
        (booking-increment uint)
        (purchase-increment uint)
    )
    (let ((current-data (default-to {
            points: u0,
            total-bookings: u0,
            total-purchases: u0,
        }
            (map-get? user-points { user: user })
        )))
        (map-set user-points { user: user } {
            points: (+ (get points current-data) points),
            total-bookings: (+ (get total-bookings current-data) booking-increment),
            total-purchases: (+ (get total-purchases current-data) purchase-increment),
        })
        (ok true)
    )
)

(define-public (mint-with-points
        (recipient principal)
        (uri (string-utf8 256))
        (booking-type (string-utf8 32))
        (location (string-utf8 64))
        (date uint)
        (expiry uint)
        (price uint)
    )
    (let ((token-id (+ (var-get last-token-id) u1)))
        (try! (nft-mint? travel-nft token-id recipient))
        (map-set token-uri { token-id: token-id } { uri: uri })
        (map-set token-metadata { token-id: token-id } {
            booking-type: booking-type,
            location: location,
            date: date,
            expiry: expiry,
            price: price,
        })
        (unwrap-panic (award-points recipient points-per-booking u1 u0))
        (var-set last-token-id token-id)
        (ok token-id)
    )
)

(define-public (buy-token-with-points (token-id uint))
    (let (
            (listing (unwrap! (map-get? market-listings { token-id: token-id })
                err-not-listed
            ))
            (price (get price listing))
            (seller (get seller listing))
            (expires (get expires listing))
        )
        (asserts! (< burn-block-height expires) err-listing-expired)
        (try! (stx-transfer? price tx-sender seller))
        (try! (nft-transfer? travel-nft token-id seller tx-sender))
        (unwrap-panic (award-points tx-sender points-per-purchase u0 u1))
        (map-delete market-listings { token-id: token-id })
        (ok true)
    )
)

(define-public (redeem-reward (reward-id uint))
    (let (
            (reward (unwrap! (map-get? point-rewards { reward-id: reward-id })
                err-not-listed
            ))
            (user-data (unwrap! (map-get? user-points { user: tx-sender })
                err-insufficient-points
            ))
            (user-points-balance (get points user-data))
            (reward-cost (get cost reward))
        )
        (asserts! (get active reward) err-not-listed)
        (asserts! (> (get available reward) u0) err-not-listed)
        (asserts! (>= user-points-balance reward-cost) err-insufficient-points)
        (map-set user-points { user: tx-sender } {
            points: (- user-points-balance reward-cost),
            total-bookings: (get total-bookings user-data),
            total-purchases: (get total-purchases user-data),
        })
        (map-set point-rewards { reward-id: reward-id } {
            name: (get name reward),
            cost: reward-cost,
            available: (- (get available reward) u1),
            active: (get active reward),
        })
        (ok true)
    )
)

(define-constant min-price-multiplier u50)
(define-constant max-price-multiplier u200)
(define-constant base-demand-threshold u5)

(define-map location-demand
    { location: (string-utf8 64) }
    {
        total-listings: uint,
        successful-sales: uint,
        average-price: uint,
        last-updated: uint,
    }
)

(define-map date-demand
    { date: uint }
    {
        total-bookings: uint,
        average-price: uint,
        demand-score: uint,
    }
)

(define-read-only (get-location-demand (location (string-utf8 64)))
    (ok (map-get? location-demand { location: location }))
)

(define-read-only (get-date-demand (date uint))
    (ok (map-get? date-demand { date: date }))
)

(define-read-only (calculate-price-suggestion
        (location (string-utf8 64))
        (date uint)
        (base-price uint)
    )
    (let (
            (location-data (default-to {
                total-listings: u0,
                successful-sales: u0,
                average-price: base-price,
                last-updated: u0,
            }
                (map-get? location-demand { location: location })
            ))
            (date-data (default-to {
                total-bookings: u0,
                average-price: base-price,
                demand-score: u100,
            }
                (map-get? date-demand { date: date })
            ))
            (location-success-rate (if (> (get total-listings location-data) u0)
                (/ (* (get successful-sales location-data) u100)
                    (get total-listings location-data)
                )
                u50
            ))
            (demand-multiplier (+ u100
                (if (> location-success-rate u70)
                    u30
                    u0
                )
                (if (> (get demand-score date-data) u150)
                    u20
                    u0
                )))
            (final-multiplier (if (> demand-multiplier max-price-multiplier)
                max-price-multiplier
                (if (< demand-multiplier min-price-multiplier)
                    min-price-multiplier
                    demand-multiplier
                )
            ))
        )
        (ok (/ (* base-price final-multiplier) u100))
    )
)

(define-private (update-location-demand
        (location (string-utf8 64))
        (price uint)
        (is-sale bool)
    )
    (let ((current-data (default-to {
            total-listings: u0,
            successful-sales: u0,
            average-price: price,
            last-updated: u0,
        }
            (map-get? location-demand { location: location })
        )))
        (map-set location-demand { location: location } {
            total-listings: (+ (get total-listings current-data) u1),
            successful-sales: (+ (get successful-sales current-data)
                (if is-sale
                    u1
                    u0
                )),
            average-price: (/ (+ (get average-price current-data) price) u2),
            last-updated: burn-block-height,
        })
        (ok true)
    )
)

(define-private (update-date-demand
        (date uint)
        (price uint)
    )
    (let ((current-data (default-to {
            total-bookings: u0,
            average-price: price,
            demand-score: u100,
        }
            (map-get? date-demand { date: date })
        )))
        (map-set date-demand { date: date } {
            total-bookings: (+ (get total-bookings current-data) u1),
            average-price: (/ (+ (get average-price current-data) price) u2),
            demand-score: (+ (get demand-score current-data) u10),
        })
        (ok true)
    )
)

(define-public (list-token-with-demand-pricing
        (token-id uint)
        (base-price uint)
        (expires uint)
    )
    (let (
            (owner (unwrap! (nft-get-owner? travel-nft token-id) err-not-token-owner))
            (metadata (unwrap! (map-get? token-metadata { token-id: token-id })
                err-not-token-owner
            ))
            (suggested-price (unwrap!
                (calculate-price-suggestion (get location metadata)
                    (get date metadata) base-price
                )
                err-price-zero
            ))
        )
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (asserts! (> base-price u0) err-price-zero)
        (asserts! (is-none (map-get? market-listings { token-id: token-id }))
            err-already-listed
        )
        (unwrap-panic (update-location-demand (get location metadata) suggested-price false))
        (map-set market-listings { token-id: token-id } {
            price: suggested-price,
            seller: tx-sender,
            expires: expires,
        })
        (ok suggested-price)
    )
)

(define-public (buy-token-with-demand-tracking (token-id uint))
    (let (
            (listing (unwrap! (map-get? market-listings { token-id: token-id })
                err-not-listed
            ))
            (metadata (unwrap! (map-get? token-metadata { token-id: token-id })
                err-not-token-owner
            ))
            (price (get price listing))
            (seller (get seller listing))
            (expires (get expires listing))
        )
        (asserts! (< burn-block-height expires) err-listing-expired)
        (try! (stx-transfer? price tx-sender seller))
        (try! (nft-transfer? travel-nft token-id seller tx-sender))
        (unwrap-panic (update-location-demand (get location metadata) price true))
        (unwrap-panic (update-date-demand (get date metadata) price))
        (map-delete market-listings { token-id: token-id })
        (ok true)
    )
)
