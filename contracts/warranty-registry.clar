;; warranty-registry
;; Records product warranties with purchase verification
;; Provides automated warranty validation, claim processing, and service coordination

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-warranty (err u102))
(define-constant err-warranty-expired (err u103))
(define-constant err-warranty-not-found (err u104))
(define-constant err-claim-not-found (err u105))
(define-constant err-invalid-claim (err u106))
(define-constant err-claim-already-processed (err u107))
(define-constant err-invalid-service-provider (err u108))
(define-constant min-warranty-period u2160) ;; 15 days in blocks (~10 min per block)
(define-constant max-warranty-period u525600) ;; ~10 years in blocks

;; warranty claim status codes
(define-constant claim-pending u1)
(define-constant claim-approved u2)
(define-constant claim-rejected u3)
(define-constant claim-completed u4)

;; data maps and vars
(define-map product-warranties 
    uint 
    {
        product-id: (string-ascii 64),
        manufacturer: principal,
        owner: principal,
        purchase-date: uint,
        warranty-start: uint,
        warranty-end: uint,
        warranty-terms: (string-ascii 256),
        purchase-proof-hash: (buff 32),
        transferable: bool,
        active: bool
    }
)

(define-map warranty-claims 
    uint 
    {
        warranty-id: uint,
        claimant: principal,
        claim-type: (string-ascii 32),
        description: (string-ascii 256),
        evidence-hash: (buff 32),
        submitted-at: uint,
        status: uint,
        assigned-provider: (optional principal),
        resolution-notes: (optional (string-ascii 256)),
        resolution-amount: uint,
        processed-at: (optional uint)
    }
)

(define-map authorized-manufacturers 
    principal 
    {
        active: bool,
        company-name: (string-ascii 64),
        added-at: uint,
        warranties-issued: uint,
        claims-processed: uint
    }
)

(define-map service-providers 
    principal 
    {
        active: bool,
        provider-name: (string-ascii 64),
        specialties: (string-ascii 128),
        added-at: uint,
        claims-handled: uint,
        rating: uint
    }
)

(define-map warranty-transfers 
    { warranty-id: uint, transfer-id: uint }
    {
        from-owner: principal,
        to-owner: principal,
        transfer-date: uint,
        transfer-proof-hash: (buff 32),
        confirmed: bool
    }
)

(define-map product-categories 
    (string-ascii 32)
    {
        default-warranty-period: uint,
        requires-registration: bool,
        claim-types: (string-ascii 128)
    }
)

(define-data-var next-warranty-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-transfer-id uint u1)
(define-data-var total-warranties uint u0)
(define-data-var total-claims uint u0)
(define-data-var total-active-warranties uint u0)

;; Initialize contract owner as first authorized manufacturer
(map-set authorized-manufacturers contract-owner {
    active: true,
    company-name: "System Administrator",
    added-at: stacks-block-height,
    warranties-issued: u0,
    claims-processed: u0
})

;; Initialize common product categories
(map-set product-categories "electronics" {
    default-warranty-period: u52560, ;; ~1 year
    requires-registration: true,
    claim-types: "defect,malfunction,damage"
})
(map-set product-categories "automotive" {
    default-warranty-period: u157680, ;; ~3 years
    requires-registration: true,
    claim-types: "defect,wear,accident"
})
(map-set product-categories "appliance" {
    default-warranty-period: u105120, ;; ~2 years
    requires-registration: false,
    claim-types: "defect,malfunction,installation"
})

;; private functions
(define-private (is-authorized-manufacturer (user principal))
    (match (map-get? authorized-manufacturers user)
        manufacturer-data (get active manufacturer-data)
        false
    )
)

(define-private (is-authorized-service-provider (user principal))
    (match (map-get? service-providers user)
        provider-data (get active provider-data)
        false
    )
)

(define-private (increment-warranty-id)
    (let ((current-id (var-get next-warranty-id)))
        (var-set next-warranty-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-claim-id)
    (let ((current-id (var-get next-claim-id)))
        (var-set next-claim-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-transfer-id)
    (let ((current-id (var-get next-transfer-id)))
        (var-set next-transfer-id (+ current-id u1))
        current-id
    )
)

(define-private (is-warranty-valid (warranty-id uint))
    (match (map-get? product-warranties warranty-id)
        warranty-data (and 
            (get active warranty-data)
            (>= (get warranty-end warranty-data) stacks-block-height)
        )
        false
    )
)

(define-private (calculate-warranty-end (start-block uint) (period-blocks uint))
    (+ start-block period-blocks)
)

;; public functions
(define-public (add-authorized-manufacturer (new-manufacturer principal) (company-name (string-ascii 64)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set authorized-manufacturers new-manufacturer {
            active: true,
            company-name: company-name,
            added-at: stacks-block-height,
            warranties-issued: u0,
            claims-processed: u0
        })
        (ok true)
    )
)

(define-public (add-service-provider (new-provider principal) (provider-name (string-ascii 64)) (specialties (string-ascii 128)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set service-providers new-provider {
            active: true,
            provider-name: provider-name,
            specialties: specialties,
            added-at: stacks-block-height,
            claims-handled: u0,
            rating: u5 ;; default rating out of 10
        })
        (ok true)
    )
)

(define-public (register-warranty 
    (product-id (string-ascii 64)) 
    (owner principal) 
    (warranty-period-blocks uint) 
    (warranty-terms (string-ascii 256))
    (purchase-proof-hash (buff 32))
    (transferable bool))
    (let ((warranty-id (increment-warranty-id))
          (warranty-start stacks-block-height)
          (warranty-end (calculate-warranty-end stacks-block-height warranty-period-blocks)))
        
        (asserts! (is-authorized-manufacturer tx-sender) err-not-authorized)
        (asserts! (>= warranty-period-blocks min-warranty-period) err-invalid-warranty)
        (asserts! (<= warranty-period-blocks max-warranty-period) err-invalid-warranty)
        
        (map-set product-warranties warranty-id {
            product-id: product-id,
            manufacturer: tx-sender,
            owner: owner,
            purchase-date: stacks-block-height,
            warranty-start: warranty-start,
            warranty-end: warranty-end,
            warranty-terms: warranty-terms,
            purchase-proof-hash: purchase-proof-hash,
            transferable: transferable,
            active: true
        })
        
        (var-set total-warranties (+ (var-get total-warranties) u1))
        (var-set total-active-warranties (+ (var-get total-active-warranties) u1))
        
        (let ((manufacturer-data (unwrap-panic (map-get? authorized-manufacturers tx-sender))))
            (map-set authorized-manufacturers tx-sender 
                (merge manufacturer-data {
                    warranties-issued: (+ (get warranties-issued manufacturer-data) u1)
                })
            )
        )
        
        (ok warranty-id)
    )
)

(define-public (submit-warranty-claim 
    (warranty-id uint) 
    (claim-type (string-ascii 32)) 
    (description (string-ascii 256))
    (evidence-hash (buff 32)))
    (let ((claim-id (increment-claim-id)))
        (match (map-get? product-warranties warranty-id)
            warranty-data (begin
                (asserts! (is-eq tx-sender (get owner warranty-data)) err-not-authorized)
                (asserts! (is-warranty-valid warranty-id) err-warranty-expired)
                
                (map-set warranty-claims claim-id {
                    warranty-id: warranty-id,
                    claimant: tx-sender,
                    claim-type: claim-type,
                    description: description,
                    evidence-hash: evidence-hash,
                    submitted-at: stacks-block-height,
                    status: claim-pending,
                    assigned-provider: none,
                    resolution-notes: none,
                    resolution-amount: u0,
                    processed-at: none
                })
                
                (var-set total-claims (+ (var-get total-claims) u1))
                (ok claim-id)
            )
            err-warranty-not-found
        )
    )
)

(define-public (process-warranty-claim 
    (claim-id uint) 
    (approve bool) 
    (resolution-notes (string-ascii 256))
    (resolution-amount uint)
    (assigned-provider (optional principal)))
    (begin
        (match (map-get? warranty-claims claim-id)
            claim-data (begin
                (let ((warranty-data (unwrap-panic (map-get? product-warranties (get warranty-id claim-data)))))
                    (asserts! (is-eq tx-sender (get manufacturer warranty-data)) err-not-authorized)
                    (asserts! (is-eq (get status claim-data) claim-pending) err-claim-already-processed)
                    
                    (map-set warranty-claims claim-id 
                        (merge claim-data {
                            status: (if approve claim-approved claim-rejected),
                            assigned-provider: assigned-provider,
                            resolution-notes: (some resolution-notes),
                            resolution-amount: resolution-amount,
                            processed-at: (some stacks-block-height)
                        })
                    )
                    
                    (let ((manufacturer-data (unwrap-panic (map-get? authorized-manufacturers tx-sender))))
                        (map-set authorized-manufacturers tx-sender 
                            (merge manufacturer-data {
                                claims-processed: (+ (get claims-processed manufacturer-data) u1)
                            })
                        )
                    )
                    
                    (ok approve)
                )
            )
            err-claim-not-found
        )
    )
)

(define-public (transfer-warranty (warranty-id uint) (new-owner principal) (transfer-proof-hash (buff 32)))
    (let ((transfer-id (increment-transfer-id)))
        (match (map-get? product-warranties warranty-id)
            warranty-data (begin
                (asserts! (is-eq tx-sender (get owner warranty-data)) err-not-authorized)
                (asserts! (get transferable warranty-data) err-invalid-warranty)
                (asserts! (get active warranty-data) err-warranty-expired)
                
                (map-set warranty-transfers { warranty-id: warranty-id, transfer-id: transfer-id } {
                    from-owner: tx-sender,
                    to-owner: new-owner,
                    transfer-date: stacks-block-height,
                    transfer-proof-hash: transfer-proof-hash,
                    confirmed: false
                })
                
                (ok transfer-id)
            )
            err-warranty-not-found
        )
    )
)

(define-public (confirm-warranty-transfer (warranty-id uint) (transfer-id uint))
    (begin
        (match (map-get? warranty-transfers { warranty-id: warranty-id, transfer-id: transfer-id })
            transfer-data (begin
                (asserts! (is-eq tx-sender (get to-owner transfer-data)) err-not-authorized)
                (asserts! (not (get confirmed transfer-data)) err-claim-already-processed)
                
                (map-set warranty-transfers { warranty-id: warranty-id, transfer-id: transfer-id }
                    (merge transfer-data { confirmed: true })
                )
                
                (match (map-get? product-warranties warranty-id)
                    warranty-data (begin
                        (map-set product-warranties warranty-id 
                            (merge warranty-data { owner: tx-sender })
                        )
                        (ok true)
                    )
                    err-warranty-not-found
                )
            )
            err-invalid-warranty
        )
    )
)

(define-public (complete-service-claim (claim-id uint) (service-notes (string-ascii 256)))
    (begin
        (asserts! (is-authorized-service-provider tx-sender) err-not-authorized)
        (match (map-get? warranty-claims claim-id)
            claim-data (begin
                (asserts! (is-eq (get status claim-data) claim-approved) err-invalid-claim)
                (asserts! (is-eq (some tx-sender) (get assigned-provider claim-data)) err-not-authorized)
                
                (map-set warranty-claims claim-id 
                    (merge claim-data {
                        status: claim-completed,
                        resolution-notes: (some service-notes)
                    })
                )
                
                (let ((provider-data (unwrap-panic (map-get? service-providers tx-sender))))
                    (map-set service-providers tx-sender 
                        (merge provider-data {
                            claims-handled: (+ (get claims-handled provider-data) u1)
                        })
                    )
                )
                
                (ok true)
            )
            err-claim-not-found
        )
    )
)

;; read-only functions
(define-read-only (get-warranty-info (warranty-id uint))
    (map-get? product-warranties warranty-id)
)

(define-read-only (get-claim-info (claim-id uint))
    (map-get? warranty-claims claim-id)
)

(define-read-only (get-manufacturer-info (manufacturer principal))
    (map-get? authorized-manufacturers manufacturer)
)

(define-read-only (get-service-provider-info (provider principal))
    (map-get? service-providers provider)
)

(define-read-only (get-transfer-info (warranty-id uint) (transfer-id uint))
    (map-get? warranty-transfers { warranty-id: warranty-id, transfer-id: transfer-id })
)

(define-read-only (get-product-category-info (category (string-ascii 32)))
    (map-get? product-categories category)
)

(define-read-only (is-warranty-active (warranty-id uint))
    (is-warranty-valid warranty-id)
)

(define-read-only (get-platform-stats)
    {
        total-warranties: (var-get total-warranties),
        total-claims: (var-get total-claims),
        active-warranties: (var-get total-active-warranties),
        next-warranty-id: (var-get next-warranty-id),
        next-claim-id: (var-get next-claim-id)
    }
)
