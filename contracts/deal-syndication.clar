(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u1))
(define-constant err-deal-not-found (err u2))
(define-constant err-insufficient-funds (err u3))

(define-map deals
  { deal-id: uint }
  {
    property-address: (string-utf8 256),
    target-amount: uint,
    raised-amount: uint,
    share-price: uint,
    syndicate-lead: principal,
    status: (string-ascii 20)
  }
)

(define-map investor-holdings
  { investor: principal, deal-id: uint }
  { shares: uint }
)

(define-data-var next-deal-id uint u1)

(define-public (create-deal (address (string-utf8 256)) (target uint) (price uint))
  (if (is-eq tx-sender contract-owner)
    (let ((deal-id (var-get next-deal-id)))
      (begin
        (map-set deals
          { deal-id: deal-id }
          {
            property-address: address,
            target-amount: target,
            raised-amount: u0,
            share-price: price,
            syndicate-lead: tx-sender,
            status: "active"
          }
        )
        (var-set next-deal-id (+ deal-id u1))
        (ok deal-id)
      )
    )
    err-owner-only
  )
)

(define-public (invest-in-deal (deal-id uint) (shares uint))
  (match (map-get? deals { deal-id: deal-id })
    deal
    (let ((investment (/ (* shares (get share-price deal)) u100)))
      (begin
        (map-set deals
          { deal-id: deal-id }
          (merge deal { raised-amount: (+ (get raised-amount deal) investment) })
        )
        (match (map-get? investor-holdings { investor: tx-sender, deal-id: deal-id })
          holdings
          (map-set investor-holdings
            { investor: tx-sender, deal-id: deal-id }
            { shares: (+ (get shares holdings) shares) }
          )
          (map-set investor-holdings
            { investor: tx-sender, deal-id: deal-id }
            { shares: shares }
          )
        )
        (ok true)
      )
    )
    err-deal-not-found
  )
)

(define-public (close-deal (deal-id uint))
  (if (is-eq tx-sender contract-owner)
    (match (map-get? deals { deal-id: deal-id })
      deal
      (begin
        (map-set deals
          { deal-id: deal-id }
          (merge deal { status: "closed" })
        )
        (ok true)
      )
      err-deal-not-found
    )
    err-owner-only
  )
)

(define-read-only (get-deal (deal-id uint))
  (map-get? deals { deal-id: deal-id })
)

(define-read-only (get-investor-shares (investor principal) (deal-id uint))
  (map-get? investor-holdings { investor: investor, deal-id: deal-id })
)


;; title: deal-syndication
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

