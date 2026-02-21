;; title: grocery_cooperative_membership
;; version: 1.0.0
;; summary: Smart contract for Grocery Cooperative Membership

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-MEMBER (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-MEMBERSHIP-TYPE (err u103))
(define-constant ERR-INSUFFICIENT-SHARES (err u104))
(define-constant ERR-NOT-FOUND (err u105))
(define-constant ERR-SHARE-TRANSFER-FAILED (err u106))

(define-constant MEMBERSHIP-TYPE-STANDARD u1)
(define-constant MEMBERSHIP-TYPE-PREMIUM u2)
(define-constant MEMBERSHIP-TYPE-PREMIUM-PLUS u3)

(define-constant STANDARD-SHARE-COST u100)
(define-constant PREMIUM-SHARE-COST u250)
(define-constant PREMIUM-PLUS-SHARE-COST u500)

(define-map members
  { member-address: principal }
  {
    membership-type: uint,
    shares-owned: uint,
    join-block: uint,
    dividend-earned: uint,
    is-active: bool
  }
)

(define-map member-transactions
  { transaction-id: uint }
  {
    member-address: principal,
    transaction-type: (string-ascii 20),
    shares-amount: uint,
    block-height: uint,
    transaction-data: (string-ascii 100)
  }
)

(define-data-var total-members uint u0)
(define-data-var total-shares-outstanding uint u0)
(define-data-var transaction-counter uint u0)
(define-data-var cooperative-balance uint u0)

(define-public (register-member (membership-type uint))
  (let
    (
      (sender tx-sender)
      (existing-member (map-get? members { member-address: sender }))
    )
    (if (is-some existing-member)
      (err ERR-ALREADY-MEMBER)
      (if (or (is-eq membership-type MEMBERSHIP-TYPE-STANDARD)
              (or (is-eq membership-type MEMBERSHIP-TYPE-PREMIUM)
                  (is-eq membership-type MEMBERSHIP-TYPE-PREMIUM-PLUS)))
        (begin
          (map-set members
            { member-address: sender }
            {
              membership-type: membership-type,
              shares-owned: u0,
              join-block: burn-block-height,
              dividend-earned: u0,
              is-active: true
            }
          )
          (var-set total-members (+ (var-get total-members) u1))
          (ok true)
        )
        (err ERR-INVALID-MEMBERSHIP-TYPE)
      )
    )
  )
)

(define-private (record-transaction (transaction-type (string-ascii 20)) (shares-amount uint))
  (let
    (
      (tx-id (+ (var-get transaction-counter) u1))
    )
    (var-set transaction-counter tx-id)
    (map-set member-transactions
      { transaction-id: tx-id }
      {
        member-address: tx-sender,
        transaction-type: transaction-type,
        shares-amount: shares-amount,
        block-height: burn-block-height,
        transaction-data: ""
      }
    )
    tx-id
  )
)

(define-private (get-share-cost-by-type (member-data { membership-type: uint, shares-owned: uint, join-block: uint, dividend-earned: uint, is-active: bool }))
  (let
    (
      (membership-type (get membership-type member-data))
    )
    (if (is-eq membership-type MEMBERSHIP-TYPE-STANDARD)
      STANDARD-SHARE-COST
      (if (is-eq membership-type MEMBERSHIP-TYPE-PREMIUM)
        PREMIUM-SHARE-COST
        PREMIUM-PLUS-SHARE-COST
      )
    )
  )
)

(define-public (purchase-shares (num-shares uint))
  (let
    (
      (sender tx-sender)
      (member-info (map-get? members { member-address: sender }))
      (member-data (unwrap! member-info (err ERR-NOT-MEMBER)))
      (share-cost (get-share-cost-by-type member-data))
      (total-cost (* num-shares share-cost))
    )
    (map-set members
      { member-address: sender }
      (merge member-data { shares-owned: (+ (get shares-owned member-data) num-shares) })
    )
    (var-set total-shares-outstanding (+ (var-get total-shares-outstanding) num-shares))
    (var-set cooperative-balance (+ (var-get cooperative-balance) total-cost))
    (let ((ignored (record-transaction "PURCHASE" num-shares)))
      (ok total-cost)
    )
  )
)

(define-public (transfer-shares (recipient principal) (num-shares uint))
  (let
    (
      (sender tx-sender)
      (sender-member (map-get? members { member-address: sender }))
      (recipient-member (map-get? members { member-address: recipient }))
    )
    (match sender-member
      sender-data
      (if (>= (get shares-owned sender-data) num-shares)
        (match recipient-member
          recipient-data
          (begin
            (map-set members
              { member-address: sender }
              (merge sender-data { shares-owned: (- (get shares-owned sender-data) num-shares) })
            )
            (map-set members
              { member-address: recipient }
              (merge recipient-data { shares-owned: (+ (get shares-owned recipient-data) num-shares) })
            )
            (let ((ignored (record-transaction "TRANSFER" num-shares)))
              (ok true)
            )
          )
          (err ERR-NOT-FOUND)
        )
        (err ERR-INSUFFICIENT-SHARES)
      )
      (err ERR-NOT-MEMBER)
    )
  )
)

(define-public (distribute-dividends (member-address principal) (dividend-amount uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (let
      (
        (member-info (map-get? members { member-address: member-address }))
      )
      (match member-info
        member-data
        (begin
          (map-set members
            { member-address: member-address }
            (merge member-data { dividend-earned: (+ (get dividend-earned member-data) dividend-amount) })
          )
          (var-set cooperative-balance (- (var-get cooperative-balance) dividend-amount))
          (let ((ignored (record-transaction "DIVIDEND" u0)))
            (ok true)
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (deactivate-membership)
  (let
    (
      (sender tx-sender)
      (member-info (map-get? members { member-address: sender }))
    )
    (match member-info
      member-data
      (if (get is-active member-data)
        (begin
          (map-set members
            { member-address: sender }
            (merge member-data { is-active: false })
          )
          (let ((ignored (record-transaction "DEACTIVATE" u0)))
            (ok true)
          )
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-MEMBER)
    )
  )
)

(define-read-only (get-member-info (member-address principal))
  (map-get? members { member-address: member-address })
)

(define-read-only (get-member-shares (member-address principal))
  (match (map-get? members { member-address: member-address })
    member-data (ok (get shares-owned member-data))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-cooperative-balance)
  (ok (var-get cooperative-balance))
)

(define-read-only (get-total-members)
  (ok (var-get total-members))
)

(define-read-only (get-total-shares-outstanding)
  (ok (var-get total-shares-outstanding))
)

(define-read-only (is-member-active (member-address principal))
  (match (map-get? members { member-address: member-address })
    member-data (ok (get is-active member-data))
    (err ERR-NOT-FOUND)
  )
)
