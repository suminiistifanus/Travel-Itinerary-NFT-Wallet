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
