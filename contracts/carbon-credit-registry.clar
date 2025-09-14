;; Carbon Credit Registry
;; NFT-based contract for issuing, tracking, and managing carbon credits

(define-non-fungible-token carbon-credit uint)

;; Constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_PROJECT_NOT_VERIFIED (err u403))
(define-constant ERR_CREDIT_RETIRED (err u410))

;; Data Variables
(define-data-var contract-admin principal tx-sender)
(define-data-var credit-counter uint u0)
(define-data-var project-counter uint u0)

;; Project Status Constants
(define-constant PROJECT_PENDING u1)
(define-constant PROJECT_VERIFIED u2)
(define-constant PROJECT_SUSPENDED u3)

;; Credit Status Constants  
(define-constant CREDIT_ACTIVE u1)
(define-constant CREDIT_LISTED u2)
(define-constant CREDIT_RETIRED u3)

;; Maps
(define-map projects
    { project-id: uint }
    {
        owner: principal,
        name: (string-ascii 100),
        project-type: (string-ascii 50), ;; "renewable-energy", "forest", "methane-capture", etc.
        location: (string-ascii 100),
        verification-standard: (string-ascii 20), ;; "VCS", "GS", "CAR", etc.
        registry-id: (string-ascii 50), ;; External registry identifier
        status: uint,
        registration-date: uint,
        total-credits-issued: uint,
        verification-expiry: uint
    }
)

(define-map carbon-credits
    { credit-id: uint }
    {
        project-id: uint,
        owner: principal,
        vintage-year: uint, ;; Year the emission reduction occurred
        co2-tonnes: uint, ;; Amount in tonnes of CO2 equivalent
        issuance-date: uint,
        status: uint,
        verification-hash: (string-ascii 64), ;; Hash of verification documents
        additional-certifications: (string-ascii 200), ;; Co-benefits, SDGs, etc.
        serial-number: (string-ascii 50) ;; Unique identifier from verification body
    }
)

(define-map project-operators
    { project-id: uint, operator: principal }
    { authorized: bool, role: (string-ascii 20) }
)

;; Registry statistics
(define-map monthly-issuance
    { year: uint, month: uint }
    { 
        total-credits: uint,
        total-tonnes: uint,
        project-count: uint
    }
)

;; Register a new carbon project
(define-public (register-project 
    (name (string-ascii 100))
    (project-type (string-ascii 50))
    (location (string-ascii 100))
    (verification-standard (string-ascii 20))
    (registry-id (string-ascii 50))
    (verification-expiry uint)
)
    (let ((project-id (+ (var-get project-counter) u1)))
        
        ;; Create project record
        (map-set projects { project-id: project-id }
            {
                owner: tx-sender,
                name: name,
                project-type: project-type,
                location: location,
                verification-standard: verification-standard,
                registry-id: registry-id,
                status: PROJECT_PENDING,
                registration-date: block-height,
                total-credits-issued: u0,
                verification-expiry: verification-expiry
            }
        )
        
        ;; Add project owner as operator
        (map-set project-operators { project-id: project-id, operator: tx-sender }
            { authorized: true, role: "owner" }
        )
        
        (var-set project-counter project-id)
        (ok project-id)
    )
)

;; Verify a project (admin only)
(define-public (verify-project (project-id uint))
    (let ((project-data (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        
        (map-set projects { project-id: project-id }
            (merge project-data { status: PROJECT_VERIFIED })
        )
        
        (ok true)
    )
)

;; Issue carbon credits for a verified project
(define-public (issue-credits 
    (project-id uint)
    (vintage-year uint)
    (co2-tonnes uint)
    (verification-hash (string-ascii 64))
    (additional-certifications (string-ascii 200))
    (serial-number (string-ascii 50))
)
    (let ((project-data (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
          (credit-id (+ (var-get credit-counter) u1)))
        
        ;; Check authorization
        (asserts! (or 
            (is-eq tx-sender (get owner project-data))
            (default-to false (get authorized (map-get? project-operators { project-id: project-id, operator: tx-sender })))
        ) ERR_UNAUTHORIZED)
        
        ;; Check project is verified
        (asserts! (is-eq (get status project-data) PROJECT_VERIFIED) ERR_PROJECT_NOT_VERIFIED)
        
        ;; Validate parameters
        (asserts! (> co2-tonnes u0) ERR_INVALID_AMOUNT)
        (asserts! (<= vintage-year u2024) ERR_INVALID_AMOUNT) ;; Reasonable vintage year check
        
        ;; Mint NFT to project owner
        (try! (nft-mint? carbon-credit credit-id (get owner project-data)))
        
        ;; Record credit details
        (map-set carbon-credits { credit-id: credit-id }
            {
                project-id: project-id,
                owner: (get owner project-data),
                vintage-year: vintage-year,
                co2-tonnes: co2-tonnes,
                issuance-date: block-height,
                status: CREDIT_ACTIVE,
                verification-hash: verification-hash,
                additional-certifications: additional-certifications,
                serial-number: serial-number
            }
        )
        
        ;; Update project statistics
        (map-set projects { project-id: project-id }
            (merge project-data 
                { total-credits-issued: (+ (get total-credits-issued project-data) u1) }
            )
        )
        
        ;; Update monthly statistics
        (update-monthly-stats vintage-year co2-tonnes)
        
        (var-set credit-counter credit-id)
        (ok credit-id)
    )
)

;; Transfer carbon credit NFT
(define-public (transfer-credit (credit-id uint) (recipient principal))
    (let ((current-owner (unwrap! (nft-get-owner? carbon-credit credit-id) ERR_NOT_FOUND))
          (credit-data (unwrap! (map-get? carbon-credits { credit-id: credit-id }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender current-owner) ERR_UNAUTHORIZED)
        (asserts! (not (is-eq (get status credit-data) CREDIT_RETIRED)) ERR_CREDIT_RETIRED)
        
        ;; Transfer NFT
        (try! (nft-transfer? carbon-credit credit-id current-owner recipient))
        
        ;; Update credit ownership
        (map-set carbon-credits { credit-id: credit-id }
            (merge credit-data { owner: recipient })
        )
        
        (ok true)
    )
)

;; Retire carbon credit (permanent offset)
(define-public (retire-credit (credit-id uint) (retirement-reason (string-ascii 100)))
    (let ((credit-data (unwrap! (map-get? carbon-credits { credit-id: credit-id }) ERR_NOT_FOUND))
          (current-owner (unwrap! (nft-get-owner? carbon-credit credit-id) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender current-owner) ERR_UNAUTHORIZED)
        (asserts! (not (is-eq (get status credit-data) CREDIT_RETIRED)) ERR_CREDIT_RETIRED)
        
        ;; Mark as retired
        (map-set carbon-credits { credit-id: credit-id }
            (merge credit-data { status: CREDIT_RETIRED })
        )
        
        ;; Burn the NFT to prevent further trading
        (try! (nft-burn? carbon-credit credit-id current-owner))
        
        ;; This would typically emit an event or call offset-tracker contract
        ;; For now, we'll just return success
        (ok true)
    )
)

;; Update credit status (for marketplace integration)
(define-public (update-credit-status (credit-id uint) (new-status uint))
    (let ((credit-data (unwrap! (map-get? carbon-credits { credit-id: credit-id }) ERR_NOT_FOUND))
          (current-owner (unwrap! (nft-get-owner? carbon-credit credit-id) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender current-owner) ERR_UNAUTHORIZED)
        (asserts! (not (is-eq (get status credit-data) CREDIT_RETIRED)) ERR_CREDIT_RETIRED)
        
        (map-set carbon-credits { credit-id: credit-id }
            (merge credit-data { status: new-status })
        )
        
        (ok true)
    )
)

;; Add project operator
(define-public (add-project-operator (project-id uint) (operator principal) (role (string-ascii 20)))
    (let ((project-data (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (get owner project-data)) ERR_UNAUTHORIZED)
        
        (map-set project-operators { project-id: project-id, operator: operator }
            { authorized: true, role: role }
        )
        
        (ok true)
    )
)

;; Helper function to update monthly statistics
(define-private (update-monthly-stats (year uint) (tonnes uint))
    (let ((current-month u1) ;; Simplified - would calculate actual month
          (current-stats (default-to 
                         { total-credits: u0, total-tonnes: u0, project-count: u0 }
                         (map-get? monthly-issuance { year: year, month: current-month }))))
        
        (map-set monthly-issuance { year: year, month: current-month }
            {
                total-credits: (+ (get total-credits current-stats) u1),
                total-tonnes: (+ (get total-tonnes current-stats) tonnes),
                project-count: (get project-count current-stats)
            }
        )
    )
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
    (map-get? projects { project-id: project-id })
)

(define-read-only (get-credit (credit-id uint))
    (map-get? carbon-credits { credit-id: credit-id })
)

(define-read-only (get-credit-owner (credit-id uint))
    (nft-get-owner? carbon-credit credit-id)
)

(define-read-only (get-registry-stats)
    {
        total-projects: (var-get project-counter),
        total-credits: (var-get credit-counter),
        contract-admin: (var-get contract-admin)
    }
)

(define-read-only (is-project-operator (project-id uint) (operator principal))
    (default-to false (get authorized (map-get? project-operators { project-id: project-id, operator: operator })))
)

(define-read-only (get-monthly-stats (year uint) (month uint))
    (map-get? monthly-issuance { year: year, month: month })
)

;; Admin functions
(define-public (set-admin (new-admin principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (var-set contract-admin new-admin)
        (ok true)
    )
)

(define-public (suspend-project (project-id uint))
    (let ((project-data (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        
        (map-set projects { project-id: project-id }
            (merge project-data { status: PROJECT_SUSPENDED })
        )
        
        (ok true)
    )
)