(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-bond-not-active (err u103))
(define-constant err-already-matured (err u104))
(define-constant err-not-matured (err u105))
(define-constant err-invalid-amount (err u106))

(define-constant err-already-listed (err u107))
(define-constant err-not-listed (err u108))
(define-constant err-invalid-price (err u109))
(define-constant err-insufficient-holdings (err u110))

(define-data-var listing-counter uint u0)
(define-data-var platform-fees-collected uint u0)


(define-data-var bond-counter uint u0)
(define-data-var total-bonds-issued uint u0)

(define-map bonds uint {
    issuer: principal,
    face-value: uint,
    interest-rate: uint,
    maturity-block: uint,
    total-supply: uint,
    remaining-supply: uint,
    payment-interval: uint,
    last-payment-block: uint,
    is-active: bool
})

(define-map bond-holdings {bond-id: uint, holder: principal} uint)
(define-map holder-bonds principal (list 100 uint))

(define-public (issue-bond 
    (face-value uint) 
    (interest-rate uint) 
    (maturity-blocks uint) 
    (total-supply uint)
    (payment-interval uint))
    (let ((bond-id (+ (var-get bond-counter) u1)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> face-value u0) err-invalid-amount)
        (asserts! (> total-supply u0) err-invalid-amount)
        (map-set bonds bond-id {
            issuer: tx-sender,
            face-value: face-value,
            interest-rate: interest-rate,
            maturity-block: (+ stacks-block-height maturity-blocks),
            total-supply: total-supply,
            remaining-supply: total-supply,
            payment-interval: payment-interval,
            last-payment-block: stacks-block-height,
            is-active: true
        })
        (var-set bond-counter bond-id)
        (var-set total-bonds-issued (+ (var-get total-bonds-issued) u1))
        (ok bond-id)))

(define-public (purchase-bond (bond-id uint) (amount uint))
    (let ((bond (unwrap! (map-get? bonds bond-id) err-not-found))
          (current-holdings (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: tx-sender})))
          (purchase-cost (* amount (get face-value bond))))
        (asserts! (get is-active bond) err-bond-not-active)
        (asserts! (>= (get remaining-supply bond) amount) err-insufficient-funds)
        (asserts! (> amount u0) err-invalid-amount)
        (try! (stx-transfer? purchase-cost tx-sender contract-owner))
        (map-set bonds bond-id 
            (merge bond {remaining-supply: (- (get remaining-supply bond) amount)}))
        (map-set bond-holdings {bond-id: bond-id, holder: tx-sender} 
            (+ current-holdings amount))
        (let ((current-bonds (default-to (list) (map-get? holder-bonds tx-sender))))
            (if (is-none (index-of current-bonds bond-id))
                (map-set holder-bonds tx-sender (unwrap! (as-max-len? (append current-bonds bond-id) u100) err-insufficient-funds))
                true))
        (ok true)))

(define-public (make-payment (bond-id uint))
    (let ((bond (unwrap! (map-get? bonds bond-id) err-not-found)))
        (asserts! (is-eq tx-sender (get issuer bond)) err-owner-only)
        (asserts! (get is-active bond) err-bond-not-active)
        (asserts! (>= stacks-block-height (+ (get last-payment-block bond) (get payment-interval bond))) err-not-matured)
        (let ((payment-per-bond (/ (* (get face-value bond) (get interest-rate bond)) u10000))
              (total-payment (* payment-per-bond (- (get total-supply bond) (get remaining-supply bond)))))
            (map-set bonds bond-id 
                (merge bond {last-payment-block: stacks-block-height}))
            (ok total-payment))))

(define-public (claim-payment (bond-id uint))
    (let ((bond (unwrap! (map-get? bonds bond-id) err-not-found))
          (holdings (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: tx-sender}))))
        (asserts! (> holdings u0) err-not-found)
        (asserts! (get is-active bond) err-bond-not-active)
        (let ((payment-per-bond (/ (* (get face-value bond) (get interest-rate bond)) u10000))
              (total-payment (* payment-per-bond holdings)))
            (try! (as-contract (stx-transfer? total-payment tx-sender tx-sender)))
            (ok total-payment))))

(define-public (mature-bond (bond-id uint))
    (let ((bond (unwrap! (map-get? bonds bond-id) err-not-found)))
        (asserts! (is-eq tx-sender (get issuer bond)) err-owner-only)
        (asserts! (>= stacks-block-height (get maturity-block bond)) err-not-matured)
        (asserts! (get is-active bond) err-already-matured)
        (map-set bonds bond-id 
            (merge bond {is-active: false}))
        (ok true)))

(define-public (redeem-bond (bond-id uint))
    (let ((bond (unwrap! (map-get? bonds bond-id) err-not-found))
          (holdings (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: tx-sender}))))
        (asserts! (> holdings u0) err-not-found)
        (asserts! (>= stacks-block-height (get maturity-block bond)) err-not-matured)
        (let ((redemption-amount (* holdings (get face-value bond))))
            (map-delete bond-holdings {bond-id: bond-id, holder: tx-sender})
            (try! (as-contract (stx-transfer? redemption-amount tx-sender tx-sender)))
            (ok redemption-amount))))

(define-read-only (get-bond-info (bond-id uint))
    (map-get? bonds bond-id))

(define-read-only (get-bond-holdings (bond-id uint) (holder principal))
    (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: holder})))

(define-read-only (get-holder-bonds (holder principal))
    (default-to (list) (map-get? holder-bonds holder)))

(define-read-only (get-total-bonds)
    (var-get total-bonds-issued))

(define-read-only (calculate-interest (bond-id uint) (holdings uint))
    (match (map-get? bonds bond-id)
        bond (ok (* holdings (/ (* (get face-value bond) (get interest-rate bond)) u10000)))
        err-not-found))

(define-read-only (is-bond-matured (bond-id uint))
    (match (map-get? bonds bond-id)
        bond (ok (>= stacks-block-height (get maturity-block bond)))
        err-not-found))

(define-read-only (get-next-payment-block (bond-id uint))
    (match (map-get? bonds bond-id)
        bond (ok (+ (get last-payment-block bond) (get payment-interval bond)))
        err-not-found))

(define-read-only (get-contract-balance)
    (stx-get-balance (as-contract tx-sender)))

(define-public (withdraw-funds (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
        (ok true)))

(define-map listings uint {
    seller: principal,
    bond-id: uint,
    quantity: uint,
    asking-price: uint,
    is-active: bool
})

(define-map seller-listings principal (list 50 uint))

(define-public (list-bond-for-sale (bond-id uint) (quantity uint) (asking-price uint))
    (let ((bond (unwrap! (map-get? bonds bond-id) err-not-found))
          (holdings (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: tx-sender})))
          (listing-id (+ (var-get listing-counter) u1)))
        (asserts! (>= holdings quantity) err-insufficient-holdings)
        (asserts! (> quantity u0) err-invalid-amount)
        (asserts! (> asking-price u0) err-invalid-price)
        (map-set listings listing-id {
            seller: tx-sender,
            bond-id: bond-id,
            quantity: quantity,
            asking-price: asking-price,
            is-active: true
        })
        (var-set listing-counter listing-id)
        (let ((current-listings (default-to (list) (map-get? seller-listings tx-sender))))
            (map-set seller-listings tx-sender 
                (unwrap! (as-max-len? (append current-listings listing-id) u50) err-insufficient-funds)))
        (ok listing-id)))

(define-public (cancel-listing (listing-id uint))
    (let ((listing (unwrap! (map-get? listings listing-id) err-not-listed)))
        (asserts! (is-eq tx-sender (get seller listing)) err-owner-only)
        (asserts! (get is-active listing) err-not-listed)
        (map-set listings listing-id (merge listing {is-active: false}))
        (ok true)))

(define-public (buy-from-listing (listing-id uint))
    (let ((listing (unwrap! (map-get? listings listing-id) err-not-listed))
          (seller (get seller listing))
          (bond-id (get bond-id listing))
          (quantity (get quantity listing))
          (asking-price (get asking-price listing))
          (platform-fee (/ (* asking-price u2) u100))
          (seller-proceeds (- asking-price platform-fee))
          (seller-holdings (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: seller})))
          (buyer-holdings (default-to u0 (map-get? bond-holdings {bond-id: bond-id, holder: tx-sender}))))
        (asserts! (get is-active listing) err-not-listed)
        (asserts! (>= seller-holdings quantity) err-insufficient-holdings)
        (asserts! (not (is-eq tx-sender seller)) err-owner-only)
        (try! (stx-transfer? asking-price tx-sender seller))
        (try! (stx-transfer? platform-fee seller contract-owner))
        (map-set bond-holdings {bond-id: bond-id, holder: seller} 
            (- seller-holdings quantity))
        (map-set bond-holdings {bond-id: bond-id, holder: tx-sender} 
            (+ buyer-holdings quantity))
        (map-set listings listing-id (merge listing {is-active: false}))
        (var-set platform-fees-collected (+ (var-get platform-fees-collected) platform-fee))
        (let ((buyer-bonds (default-to (list) (map-get? holder-bonds tx-sender))))
            (if (is-none (index-of buyer-bonds bond-id))
                (map-set holder-bonds tx-sender 
                    (unwrap! (as-max-len? (append buyer-bonds bond-id) u100) err-insufficient-funds))
                true))
        (ok true)))

(define-read-only (get-listing (listing-id uint))
    (map-get? listings listing-id))

(define-read-only (get-seller-listings (seller principal))
    (default-to (list) (map-get? seller-listings seller)))

(define-read-only (get-platform-fees)
    (var-get platform-fees-collected))