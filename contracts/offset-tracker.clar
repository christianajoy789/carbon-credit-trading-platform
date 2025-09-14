;; Offset Tracker
;; Tracks carbon offset activities and maintains impact ledger

;; Constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_ALREADY_RETIRED (err u409))
(define-constant ERR_INVALID_PERIOD (err u410))

;; Data Variables
(define-data-var retirement-counter uint u0)
(define-data-var certificate-counter uint u0)
(define-data-var tracker-admin principal tx-sender)

;; Retirement Categories
(define-constant RETIREMENT_VOLUNTARY u1)
(define-constant RETIREMENT_COMPLIANCE u2)
(define-constant RETIREMENT_CORPORATE u3)

;; Maps
(define-map retirements
    { retirement-id: uint }
    {
        credit-id: uint,
        retiree: principal,
        retirement-category: uint,
        retirement-reason: (string-ascii 200),
        beneficiary: (optional (string-ascii 100)), ;; For third-party retirements
        retirement-date: uint,
        co2-tonnes-retired: uint,
        project-type: (string-ascii 50),
        vintage-year: uint,
        certificate-issued: bool
    }
)

(define-map retirement-certificates
    { certificate-id: uint }
    {
        retirement-id: uint,
        certificate-holder: principal,
        certificate-hash: (string-ascii 64), ;; IPFS hash or similar
        issue-date: uint,
        verification-status: bool
    }
)

;; Organization offset tracking
(define-map organization-offsets
    { organization: principal, year: uint }
    {
        total-offsets: uint,
        offset-categories: (string-ascii 200), ;; JSON-like string of categories
        verification-level: (string-ascii 20), ;; "self-reported", "third-party", "certified"
        last-updated: uint
    }
)

;; Impact tracking by project type and period
(define-map impact-summary
    { project-type: (string-ascii 50), year: uint, month: uint }
    {
        total-retired: uint,
        retirement-count: uint,
        average-vintage: uint,
        top-retiree: (optional principal)
    }
)

;; Global impact statistics
(define-map global-impact
    { period: (string-ascii 10) } ;; "all-time", "yearly", "monthly"
    {
        total-tonnes-retired: uint,
        total-retirements: uint,
        unique-retirees: uint,
        project-types-count: uint,
        last-updated: uint
    }
)

;; Offset leaderboard
(define-map offset-leaderboard
    { retiree: principal }
    {
        total-offsets: uint,
        retirement-count: uint,
        first-offset-date: uint,
        largest-single-offset: uint,
        preferred-project-type: (string-ascii 50)
    }
)

;; Retire carbon credit and record offset
(define-public (retire-credit 
    (credit-id uint)
    (retirement-category uint)
    (retirement-reason (string-ascii 200))
    (beneficiary (optional (string-ascii 100)))
    (co2-tonnes uint)
    (project-type (string-ascii 50))
    (vintage-year uint)
)
    (let ((retirement-id (+ (var-get retirement-counter) u1)))
        
        ;; Validate inputs
        (asserts! (> co2-tonnes u0) ERR_INVALID_AMOUNT)
        (asserts! (or (is-eq retirement-category RETIREMENT_VOLUNTARY)
                     (is-eq retirement-category RETIREMENT_COMPLIANCE)
                     (is-eq retirement-category RETIREMENT_CORPORATE)) ERR_INVALID_AMOUNT)
        
        ;; In a complete system, would verify credit ownership and call registry
        ;; For now, we'll record the retirement
        
        ;; Record retirement
        (map-set retirements { retirement-id: retirement-id }
            {
                credit-id: credit-id,
                retiree: tx-sender,
                retirement-category: retirement-category,
                retirement-reason: retirement-reason,
                beneficiary: beneficiary,
                retirement-date: block-height,
                co2-tonnes-retired: co2-tonnes,
                project-type: project-type,
                vintage-year: vintage-year,
                certificate-issued: false
            }
        )
        
        ;; Update organization offsets for current year
        (update-organization-offsets tx-sender co2-tonnes)
        
        ;; Update impact summaries
        (update-impact-summary project-type co2-tonnes vintage-year)
        
        ;; Update global impact statistics
        (update-global-impact co2-tonnes)
        
        ;; Update offset leaderboard
        (update-offset-leaderboard tx-sender co2-tonnes project-type)
        
        (var-set retirement-counter retirement-id)
        (ok retirement-id)
    )
)

;; Issue retirement certificate
(define-public (issue-certificate (retirement-id uint) (certificate-hash (string-ascii 64)))
    (let ((retirement-data (unwrap! (map-get? retirements { retirement-id: retirement-id }) ERR_NOT_FOUND))
          (certificate-id (+ (var-get certificate-counter) u1)))
        
        ;; Only retiree or admin can issue certificate
        (asserts! (or (is-eq tx-sender (get retiree retirement-data))
                     (is-eq tx-sender (var-get tracker-admin))) ERR_UNAUTHORIZED)
        
        ;; Create certificate
        (map-set retirement-certificates { certificate-id: certificate-id }
            {
                retirement-id: retirement-id,
                certificate-holder: (get retiree retirement-data),
                certificate-hash: certificate-hash,
                issue-date: block-height,
                verification-status: (is-eq tx-sender (var-get tracker-admin))
            }
        )
        
        ;; Mark retirement as having certificate issued
        (map-set retirements { retirement-id: retirement-id }
            (merge retirement-data { certificate-issued: true })
        )
        
        (var-set certificate-counter certificate-id)
        (ok certificate-id)
    )
)

;; Update organization offset tracking
(define-private (update-organization-offsets (organization principal) (tonnes uint))
    (let ((current-year u2024) ;; Simplified - would calculate actual year
          (current-offsets (default-to 
                           { total-offsets: u0, offset-categories: "", verification-level: "self-reported", last-updated: u0 }
                           (map-get? organization-offsets { organization: organization, year: current-year }))))
        
        (map-set organization-offsets { organization: organization, year: current-year }
            {
                total-offsets: (+ (get total-offsets current-offsets) tonnes),
                offset-categories: (get offset-categories current-offsets), ;; Would update with new categories
                verification-level: (get verification-level current-offsets),
                last-updated: block-height
            }
        )
    )
)

;; Update impact summary statistics
(define-private (update-impact-summary (project-type (string-ascii 50)) (tonnes uint) (vintage-year uint))
    (let ((current-year u2024) ;; Simplified
          (current-month u1) ;; Simplified
          (current-impact (default-to 
                          { total-retired: u0, retirement-count: u0, average-vintage: vintage-year, top-retiree: none }
                          (map-get? impact-summary { project-type: project-type, year: current-year, month: current-month }))))
        
        (map-set impact-summary { project-type: project-type, year: current-year, month: current-month }
            {
                total-retired: (+ (get total-retired current-impact) tonnes),
                retirement-count: (+ (get retirement-count current-impact) u1),
                average-vintage: (/ (+ (* (get average-vintage current-impact) (get retirement-count current-impact))
                                      vintage-year)
                                   (+ (get retirement-count current-impact) u1)),
                top-retiree: (some tx-sender) ;; Simplified - would track largest retiree
            }
        )
    )
)

;; Update global impact statistics
(define-private (update-global-impact (tonnes uint))
    (let ((all-time-stats (default-to 
                          { total-tonnes-retired: u0, total-retirements: u0, unique-retirees: u0, 
                            project-types-count: u0, last-updated: u0 }
                          (map-get? global-impact { period: "all-time" }))))
        
        (map-set global-impact { period: "all-time" }
            {
                total-tonnes-retired: (+ (get total-tonnes-retired all-time-stats) tonnes),
                total-retirements: (+ (get total-retirements all-time-stats) u1),
                unique-retirees: (get unique-retirees all-time-stats), ;; Would need more complex tracking
                project-types-count: (get project-types-count all-time-stats),
                last-updated: block-height
            }
        )
    )
)

;; Update offset leaderboard
(define-private (update-offset-leaderboard (retiree principal) (tonnes uint) (project-type (string-ascii 50)))
    (let ((current-stats (default-to 
                         { total-offsets: u0, retirement-count: u0, first-offset-date: block-height,
                           largest-single-offset: u0, preferred-project-type: project-type }
                         (map-get? offset-leaderboard { retiree: retiree }))))
        
        (map-set offset-leaderboard { retiree: retiree }
            {
                total-offsets: (+ (get total-offsets current-stats) tonnes),
                retirement-count: (+ (get retirement-count current-stats) u1),
                first-offset-date: (get first-offset-date current-stats),
                largest-single-offset: (if (> tonnes (get largest-single-offset current-stats))
                                       tonnes
                                       (get largest-single-offset current-stats)),
                preferred-project-type: project-type ;; Simplified - would track most common type
            }
        )
    )
)

;; Verify retirement certificate (admin only)
(define-public (verify-certificate (certificate-id uint))
    (let ((certificate-data (unwrap! (map-get? retirement-certificates { certificate-id: certificate-id }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (var-get tracker-admin)) ERR_UNAUTHORIZED)
        
        (map-set retirement-certificates { certificate-id: certificate-id }
            (merge certificate-data { verification-status: true })
        )
        
        (ok true)
    )
)

;; Set organization verification level (admin only)
(define-public (set-organization-verification 
    (organization principal) 
    (year uint) 
    (verification-level (string-ascii 20))
)
    (let ((org-data (unwrap! (map-get? organization-offsets { organization: organization, year: year }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (var-get tracker-admin)) ERR_UNAUTHORIZED)
        
        (map-set organization-offsets { organization: organization, year: year }
            (merge org-data { verification-level: verification-level })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-retirement (retirement-id uint))
    (map-get? retirements { retirement-id: retirement-id })
)

(define-read-only (get-certificate (certificate-id uint))
    (map-get? retirement-certificates { certificate-id: certificate-id })
)

(define-read-only (get-organization-offsets (organization principal) (year uint))
    (map-get? organization-offsets { organization: organization, year: year })
)

(define-read-only (get-impact-summary (project-type (string-ascii 50)) (year uint) (month uint))
    (map-get? impact-summary { project-type: project-type, year: year, month: month })
)

(define-read-only (get-global-impact (period (string-ascii 10)))
    (map-get? global-impact { period: period })
)

(define-read-only (get-offset-leaderboard (retiree principal))
    (map-get? offset-leaderboard { retiree: retiree })
)

(define-read-only (get-tracker-stats)
    {
        total-retirements: (var-get retirement-counter),
        total-certificates: (var-get certificate-counter),
        tracker-admin: (var-get tracker-admin)
    }
)

;; Calculate organization's carbon footprint reduction percentage
(define-read-only (calculate-footprint-reduction (organization principal) (baseline-emissions uint) (year uint))
    (match (map-get? organization-offsets { organization: organization, year: year })
        offsets (let ((offset-percentage (/ (* (get total-offsets offsets) u100) baseline-emissions)))
                 (some {
                     offset-tonnes: (get total-offsets offsets),
                     baseline-emissions: baseline-emissions,
                     reduction-percentage: offset-percentage,
                     verification-level: (get verification-level offsets)
                 }))
        none
    )
)

;; Get retirement history for organization
(define-read-only (get-organization-retirement-summary (organization principal))
    ;; This would need to iterate through retirements - simplified for now
    {
        total-years-active: u1, ;; Would calculate actual years
        total-tonnes-retired: u0, ;; Would sum up across all years
        preferred-project-types: "", ;; Would analyze project type preferences
        consistency-score: u0 ;; Would calculate based on regular retirement activity
    }
)

;; Admin functions
(define-public (set-admin (new-admin principal))
    (begin
        (asserts! (is-eq tx-sender (var-get tracker-admin)) ERR_UNAUTHORIZED)
        (var-set tracker-admin new-admin)
        (ok true)
    )
)

;; Bulk update global statistics (admin only)
(define-public (update-global-statistics)
    (begin
        (asserts! (is-eq tx-sender (var-get tracker-admin)) ERR_UNAUTHORIZED)
        ;; This would recalculate all global statistics
        ;; For now, just mark as updated
        (map-set global-impact { period: "all-time" }
            (merge 
                (default-to { total-tonnes-retired: u0, total-retirements: u0, unique-retirees: u0,
                             project-types-count: u0, last-updated: u0 }
                           (map-get? global-impact { period: "all-time" }))
                { last-updated: block-height }
            )
        )
        (ok true)
    )
)