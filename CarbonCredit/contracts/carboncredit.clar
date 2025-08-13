;; Carbon Credit - Tokenized Carbon Offset Marketplace

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-invalid-project (err u101))
(define-constant err-project-exists (err u102))
(define-constant err-insufficient-credits (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-not-verified (err u105))
(define-constant err-already-retired (err u106))
(define-constant err-invalid-price (err u107))
(define-constant err-listing-not-found (err u108))
(define-constant err-own-listing (err u109))
(define-constant err-expired-vintage (err u110))
(define-constant err-paused (err u111))
(define-constant err-invalid-verifier (err u112))
(define-constant err-duplicate-serial (err u113))

;; Data Variables
(define-data-var credit-counter uint u0)
(define-data-var project-counter uint u0)
(define-data-var listing-counter uint u0)
(define-data-var total-supply uint u0)
(define-data-var total-retired uint u0)
(define-data-var marketplace-fee uint u25) ;; 0.25% = 25 basis points
(define-data-var min-vintage uint u2020)
(define-data-var verification-threshold uint u3)
(define-data-var emergency-pause bool false)

;; Data Maps
(define-map projects
    uint
    {
        name: (string-utf8 100),
        location: (string-utf8 50),
        project-type: (string-ascii 30),
        vintage-year: uint,
        total-credits: uint,
        available-credits: uint,
        retired-credits: uint,
        price-per-ton: uint,
        verified: bool,
        verifier-count: uint,
        owner: principal,
        active: bool
    }
)

(define-map credit-balances
    {owner: principal, project-id: uint}
    {
        balance: uint,
        retired: uint,
        purchased-at: uint,
        last-transfer: uint
    }
)

(define-map retirement-certificates
    uint
    {
        retiree: principal,
        project-id: uint,
        amount: uint,
        retirement-date: uint,
        purpose: (string-utf8 200),
        serial-number: (buff 32)
    }
)

(define-map marketplace-listings
    uint
    {
        seller: principal,
        project-id: uint,
        amount: uint,
        price-per-unit: uint,
        listed-at: uint,
        expires-at: uint,
        sold: uint,
        active: bool
    }
)

(define-map verifiers
    principal
    {
        name: (string-utf8 50),
        verifications: uint,
        reputation: uint,
        active: bool
    }
)

(define-map project-verifications
    {project-id: uint, verifier: principal}
    {
        verified: bool,
        timestamp: uint,
        notes: (string-utf8 200)
    }
)

(define-map user-impact
    principal
    {
        total-retired: uint,
        total-purchased: uint,
        projects-supported: uint,
        certificates-issued: uint
    }
)

;; Private Functions
(define-private (calculate-fee (amount uint))
    (/ (* amount (var-get marketplace-fee)) u10000)
)

(define-private (is-project-verified (project-id uint))
    (match (map-get? projects project-id)
        project (and (get verified project) 
                    (>= (get verifier-count project) (var-get verification-threshold)))
        false
    )
)

(define-private (generate-serial (retiree principal) (amount uint))
    (sha256 (concat (unwrap! (to-consensus-buff? retiree) 0x00) 
                   (unwrap! (to-consensus-buff? amount) 0x00)))
)

(define-private (update-user-impact (user principal) (field (string-ascii 20)) (amount uint))
    (let ((impact (default-to {total-retired: u0, total-purchased: u0, 
                              projects-supported: u0, certificates-issued: u0}
                             (map-get? user-impact user))))
        (if (is-eq field "retired")
            (map-set user-impact user 
                (merge impact {
                    total-retired: (+ (get total-retired impact) amount),
                    certificates-issued: (+ (get certificates-issued impact) u1)
                }))
        (if (is-eq field "purchased")
            (map-set user-impact user 
                (merge impact {
                    total-purchased: (+ (get total-purchased impact) amount),
                    projects-supported: (+ (get projects-supported impact) u1)
                }))
            false))
    )
)

;; Public Functions
(define-public (create-project (name (string-utf8 100)) (location (string-utf8 50))
                               (project-type (string-ascii 30)) (vintage-year uint)
                               (total-credits uint) (price-per-ton uint))
    (let ((project-id (+ (var-get project-counter) u1)))
        (asserts! (>= vintage-year (var-get min-vintage)) err-expired-vintage)
        (asserts! (> total-credits u0) err-invalid-amount)
        (asserts! (> price-per-ton u0) err-invalid-price)
        
        (map-set projects project-id {
            name: name,
            location: location,
            project-type: project-type,
            vintage-year: vintage-year,
            total-credits: total-credits,
            available-credits: total-credits,
            retired-credits: u0,
            price-per-ton: price-per-ton,
            verified: false,
            verifier-count: u0,
            owner: tx-sender,
            active: true
        })
        
        (map-set credit-balances {owner: tx-sender, project-id: project-id} {
            balance: total-credits,
            retired: u0,
            purchased-at: stacks-block-height,
            last-transfer: stacks-block-height
        })
        
        (var-set project-counter project-id)
        (var-set total-supply (+ (var-get total-supply) total-credits))
        
        (ok project-id)
    )
)

(define-public (verify-project (project-id uint) (notes (string-utf8 200)))
    (let ((project (unwrap! (map-get? projects project-id) err-invalid-project))
          (verifier-info (unwrap! (map-get? verifiers tx-sender) err-invalid-verifier)))
        
        (asserts! (get active verifier-info) err-unauthorized)
        (asserts! (get active project) err-invalid-project)
        
        (match (map-get? project-verifications {project-id: project-id, verifier: tx-sender})
            existing (asserts! false err-unauthorized)
            true
        )
        
        (map-set project-verifications {project-id: project-id, verifier: tx-sender} {
            verified: true,
            timestamp: stacks-block-height,
            notes: notes
        })
        
        (let ((new-count (+ (get verifier-count project) u1)))
            (map-set projects project-id
                (merge project {
                    verifier-count: new-count,
                    verified: (>= new-count (var-get verification-threshold))
                }))
        )
        
        (map-set verifiers tx-sender
            (merge verifier-info {
                verifications: (+ (get verifications verifier-info) u1),
                reputation: (+ (get reputation verifier-info) u10)
            }))
        
        (ok true)
    )
)

(define-public (list-credits (project-id uint) (amount uint) (price-per-unit uint) (duration uint))
    (let ((listing-id (+ (var-get listing-counter) u1))
          (balance-info (unwrap! (map-get? credit-balances {owner: tx-sender, project-id: project-id})
                                err-insufficient-credits)))
        
        (asserts! (not (var-get emergency-pause)) err-paused)
        (asserts! (is-project-verified project-id) err-not-verified)
        (asserts! (<= amount (get balance balance-info)) err-insufficient-credits)
        (asserts! (> price-per-unit u0) err-invalid-price)
        (asserts! (> duration u0) err-invalid-amount)
        
        (map-set marketplace-listings listing-id {
            seller: tx-sender,
            project-id: project-id,
            amount: amount,
            price-per-unit: price-per-unit,
            listed-at: stacks-block-height,
            expires-at: (+ stacks-block-height duration),
            sold: u0,
            active: true
        })
        
        (map-set credit-balances {owner: tx-sender, project-id: project-id}
            (merge balance-info {
                balance: (- (get balance balance-info) amount)
            }))
        
        (var-set listing-counter listing-id)
        (ok listing-id)
    )
)

(define-public (buy-credits (listing-id uint) (amount uint))
    (let ((listing (unwrap! (map-get? marketplace-listings listing-id) err-listing-not-found))
          (total-cost (* amount (get price-per-unit listing)))
          (fee (calculate-fee total-cost)))
        
        (asserts! (not (var-get emergency-pause)) err-paused)
        (asserts! (get active listing) err-listing-not-found)
        (asserts! (not (is-eq tx-sender (get seller listing))) err-own-listing)
        (asserts! (<= amount (- (get amount listing) (get sold listing))) err-insufficient-credits)
        (asserts! (< stacks-block-height (get expires-at listing)) err-listing-not-found)
        (asserts! (>= (stx-get-balance tx-sender) (+ total-cost fee)) err-insufficient-credits)
        
        (try! (stx-transfer? total-cost tx-sender (get seller listing)))
        (try! (stx-transfer? fee tx-sender contract-owner))
        
        (match (map-get? credit-balances {owner: tx-sender, project-id: (get project-id listing)})
            existing
            (map-set credit-balances {owner: tx-sender, project-id: (get project-id listing)}
                (merge existing {
                    balance: (+ (get balance existing) amount),
                    purchased-at: stacks-block-height,
                    last-transfer: stacks-block-height
                }))
            (map-set credit-balances {owner: tx-sender, project-id: (get project-id listing)} {
                balance: amount,
                retired: u0,
                purchased-at: stacks-block-height,
                last-transfer: stacks-block-height
            })
        )
        
        (map-set marketplace-listings listing-id
            (merge listing {
                sold: (+ (get sold listing) amount),
                active: (< (+ (get sold listing) amount) (get amount listing))
            }))
        
        (update-user-impact tx-sender "purchased" amount)
        
        (ok amount)
    )
)

(define-public (retire-credits (project-id uint) (amount uint) (purpose (string-utf8 200)))
    (let ((balance-info (unwrap! (map-get? credit-balances {owner: tx-sender, project-id: project-id})
                                err-insufficient-credits))
          (project (unwrap! (map-get? projects project-id) err-invalid-project))
          (cert-id (+ (var-get credit-counter) u1))
          (serial (generate-serial tx-sender amount)))
        
        (asserts! (<= amount (get balance balance-info)) err-insufficient-credits)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set credit-balances {owner: tx-sender, project-id: project-id}
            (merge balance-info {
                balance: (- (get balance balance-info) amount),
                retired: (+ (get retired balance-info) amount)
            }))
        
        (map-set projects project-id
            (merge project {
                available-credits: (- (get available-credits project) amount),
                retired-credits: (+ (get retired-credits project) amount)
            }))
        
        (map-set retirement-certificates cert-id {
            retiree: tx-sender,
            project-id: project-id,
            amount: amount,
            retirement-date: stacks-block-height,
            purpose: purpose,
            serial-number: serial
        })
        
        (var-set credit-counter cert-id)
        (var-set total-retired (+ (var-get total-retired) amount))
        (update-user-impact tx-sender "retired" amount)
        
        (ok cert-id)
    )
)

(define-public (transfer-credits (recipient principal) (project-id uint) (amount uint))
    (let ((sender-balance (unwrap! (map-get? credit-balances {owner: tx-sender, project-id: project-id})
                                  err-insufficient-credits)))
        
        (asserts! (not (var-get emergency-pause)) err-paused)
        (asserts! (<= amount (get balance sender-balance)) err-insufficient-credits)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (not (is-eq tx-sender recipient)) err-unauthorized)
        
        (map-set credit-balances {owner: tx-sender, project-id: project-id}
            (merge sender-balance {
                balance: (- (get balance sender-balance) amount),
                last-transfer: stacks-block-height
            }))
        
        (match (map-get? credit-balances {owner: recipient, project-id: project-id})
            recipient-balance
            (map-set credit-balances {owner: recipient, project-id: project-id}
                (merge recipient-balance {
                    balance: (+ (get balance recipient-balance) amount),
                    last-transfer: stacks-block-height
                }))
            (map-set credit-balances {owner: recipient, project-id: project-id} {
                balance: amount,
                retired: u0,
                purchased-at: stacks-block-height,
                last-transfer: stacks-block-height
            })
        )
        
        (ok true)
    )
)

(define-public (cancel-listing (listing-id uint))
    (let ((listing (unwrap! (map-get? marketplace-listings listing-id) err-listing-not-found)))
        
        (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
        (asserts! (get active listing) err-listing-not-found)
        
        (let ((unsold (- (get amount listing) (get sold listing))))
            (match (map-get? credit-balances {owner: tx-sender, project-id: (get project-id listing)})
                balance-info
                (map-set credit-balances {owner: tx-sender, project-id: (get project-id listing)}
                    (merge balance-info {
                        balance: (+ (get balance balance-info) unsold)
                    }))
                false
            )
        )
        
        (map-set marketplace-listings listing-id
            (merge listing {active: false}))
        
        (ok true)
    )
)

;; Admin Functions
(define-public (add-verifier (verifier principal) (name (string-utf8 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        
        (map-set verifiers verifier {
            name: name,
            verifications: u0,
            reputation: u100,
            active: true
        })
        
        (ok true)
    )
)

(define-public (set-marketplace-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (<= new-fee u500) err-invalid-amount) ;; Max 5%
        (var-set marketplace-fee new-fee)
        (ok true)
    )
)

(define-public (toggle-emergency-pause)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (var-set emergency-pause (not (var-get emergency-pause)))
        (ok (var-get emergency-pause))
    )
)

;; Read-only Functions
(define-read-only (get-project (project-id uint))
    (map-get? projects project-id)
)

(define-read-only (get-balance (owner principal) (project-id uint))
    (default-to {balance: u0, retired: u0, purchased-at: u0, last-transfer: u0}
        (map-get? credit-balances {owner: owner, project-id: project-id}))
)

(define-read-only (get-certificate (cert-id uint))
    (map-get? retirement-certificates cert-id)
)

(define-read-only (get-listing (listing-id uint))
    (map-get? marketplace-listings listing-id)
)

(define-read-only (get-user-impact (user principal))
    (default-to {total-retired: u0, total-purchased: u0, 
                projects-supported: u0, certificates-issued: u0}
        (map-get? user-impact user))
)

(define-read-only (get-protocol-stats)
    {
        total-projects: (var-get project-counter),
        total-supply: (var-get total-supply),
        total-retired: (var-get total-retired),
        total-listings: (var-get listing-counter),
        marketplace-fee: (var-get marketplace-fee),
        emergency-pause: (var-get emergency-pause)
    }
)