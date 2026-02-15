;; CurrentActivate - IP Tokenization & Royalty Distribution Platform
;; A Stacks blockchain smart contract for creator economy

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))

;; Data Variables
(define-data-var next-ip-id uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (basis points)

;; Data Maps
(define-map creators 
    principal 
    {
        verified: bool,
        total-ips: uint,
        total-earnings: uint
    }
)

(define-map intellectual-property
    uint ;; IP ID
    {
        creator: principal,
        title: (string-ascii 100),
        total-shares: uint,
        available-shares: uint,
        share-price: uint,
        total-revenue: uint,
        active: bool
    }
)

(define-map ip-ownership
    { ip-id: uint, owner: principal }
    { shares: uint }
)

(define-map revenue-streams
    uint ;; IP ID
    {
        total-distributed: uint,
        pending-distribution: uint
    }
)

(define-map collaborators
    { ip-id: uint, collaborator: principal }
    { share-percentage: uint }
)

;; Read-only functions

(define-read-only (get-creator (creator-address principal))
    (map-get? creators creator-address)
)

(define-read-only (get-ip-details (ip-id uint))
    (map-get? intellectual-property ip-id)
)

(define-read-only (get-ownership (ip-id uint) (owner principal))
    (default-to 
        { shares: u0 }
        (map-get? ip-ownership { ip-id: ip-id, owner: owner })
    )
)

(define-read-only (get-revenue-info (ip-id uint))
    (map-get? revenue-streams ip-id)
)

(define-read-only (get-collaborator-share (ip-id uint) (collaborator principal))
    (map-get? collaborators { ip-id: ip-id, collaborator: collaborator })
)

(define-read-only (get-platform-fee)
    (var-get platform-fee-percentage)
)

;; Public functions

;; Register as a creator
(define-public (register-creator)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? creators caller)) err-already-exists)
        (ok (map-set creators caller {
            verified: true,
            total-ips: u0,
            total-earnings: u0
        }))
    )
)

;; Create new IP token
(define-public (create-ip (title (string-ascii 100)) (total-shares uint) (share-price uint))
    (let
        (
            (caller tx-sender)
            (ip-id (var-get next-ip-id))
            (creator-data (unwrap! (map-get? creators caller) err-not-found))
        )
        (asserts! (> total-shares u0) err-invalid-amount)
        (asserts! (> share-price u0) err-invalid-amount)
        
        ;; Create IP record
        (map-set intellectual-property ip-id {
            creator: caller,
            title: title,
            total-shares: total-shares,
            available-shares: total-shares,
            share-price: share-price,
            total-revenue: u0,
            active: true
        })
        
        ;; Initialize revenue stream
        (map-set revenue-streams ip-id {
            total-distributed: u0,
            pending-distribution: u0
        })
        
        ;; Update creator stats
        (map-set creators caller (merge creator-data {
            total-ips: (+ (get total-ips creator-data) u1)
        }))
        
        ;; Increment IP counter
        (var-set next-ip-id (+ ip-id u1))
        
        (ok ip-id)
    )
)

;; Purchase IP shares
(define-public (purchase-shares (ip-id uint) (share-count uint))
    (let
        (
            (caller tx-sender)
            (ip-data (unwrap! (map-get? intellectual-property ip-id) err-not-found))
            (total-cost (* share-count (get share-price ip-data)))
            (current-ownership (get shares (get-ownership ip-id caller)))
        )
        (asserts! (get active ip-data) err-unauthorized)
        (asserts! (>= (get available-shares ip-data) share-count) err-invalid-amount)
        
        ;; Transfer payment to creator
        (try! (stx-transfer? total-cost caller (get creator ip-data)))
        
        ;; Update IP availability
        (map-set intellectual-property ip-id (merge ip-data {
            available-shares: (- (get available-shares ip-data) share-count)
        }))
        
        ;; Update ownership
        (map-set ip-ownership 
            { ip-id: ip-id, owner: caller }
            { shares: (+ current-ownership share-count) }
        )
        
        (ok true)
    )
)

;; Add collaborator to IP
(define-public (add-collaborator (ip-id uint) (collaborator principal) (share-percentage uint))
    (let
        (
            (caller tx-sender)
            (ip-data (unwrap! (map-get? intellectual-property ip-id) err-not-found))
        )
        (asserts! (is-eq caller (get creator ip-data)) err-unauthorized)
        (asserts! (<= share-percentage u10000) err-invalid-amount) ;; Max 100%
        
        (ok (map-set collaborators 
            { ip-id: ip-id, collaborator: collaborator }
            { share-percentage: share-percentage }
        ))
    )
)

;; Distribute revenue to IP holders
(define-public (distribute-revenue (ip-id uint) (revenue-amount uint))
    (let
        (
            (caller tx-sender)
            (ip-data (unwrap! (map-get? intellectual-property ip-id) err-not-found))
            (revenue-data (unwrap! (map-get? revenue-streams ip-id) err-not-found))
            (platform-fee (/ (* revenue-amount (var-get platform-fee-percentage)) u10000))
            (distributable-amount (- revenue-amount platform-fee))
        )
        (asserts! (is-eq caller (get creator ip-data)) err-unauthorized)
        
        ;; Transfer platform fee to contract owner
        (try! (stx-transfer? platform-fee caller contract-owner))
        
        ;; Update revenue tracking
        (map-set revenue-streams ip-id {
            total-distributed: (+ (get total-distributed revenue-data) distributable-amount),
            pending-distribution: (+ (get pending-distribution revenue-data) distributable-amount)
        })
        
        (map-set intellectual-property ip-id (merge ip-data {
            total-revenue: (+ (get total-revenue ip-data) revenue-amount)
        }))
        
        (ok distributable-amount)
    )
)

;; Claim revenue share (simplified - would need more complex logic for actual distribution)
(define-public (claim-revenue (ip-id uint))
    (let
        (
            (caller tx-sender)
            (ownership (get shares (get-ownership ip-id caller)))
            (ip-data (unwrap! (map-get? intellectual-property ip-id) err-not-found))
            (revenue-data (unwrap! (map-get? revenue-streams ip-id) err-not-found))
        )
        (asserts! (> ownership u0) err-unauthorized)
        
        ;; Calculate share based on ownership percentage
        (let
            (
                (ownership-percentage (/ (* ownership u10000) (get total-shares ip-data)))
                (claimable-amount (/ (* (get pending-distribution revenue-data) ownership-percentage) u10000))
            )
            (asserts! (> claimable-amount u0) err-invalid-amount)
            
            ;; Transfer revenue share
            (try! (stx-transfer? claimable-amount (get creator ip-data) caller))
            
            (ok claimable-amount)
        )
    )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
        (ok (var-set platform-fee-percentage new-fee))
    )
)

;; Initialize contract
(begin
    (map-set creators contract-owner {
        verified: true,
        total-ips: u0,
        total-earnings: u0
    })
)