;; Environmental Impact Grant Platform
;; A decentralized ecosystem funding platform that enables transparent grant creation,
;; application management, and automated fund distribution for environmental projects.
;; This contract facilitates eco-friendly initiatives by connecting grant creators
;; with environmental project applicants through a trustless, blockchain-based system.

;; CONSTANTS - Error Codes
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-DUPLICATE-ENTRY (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-PARAMETER (err u104))
(define-constant ERR-PROGRAM-DISABLED (err u105))
(define-constant ERR-DUPLICATE-APPLICATION (err u106))
(define-constant ERR-INVALID-STATUS (err u107))
(define-constant ERR-ALREADY-PROCESSED (err u108))
(define-constant ERR-PERMISSION-DENIED (err u109))

;; CONSTANTS - System Configuration
(define-constant platform-administrator tx-sender)
(define-constant minimum-grant-amount u1000000) ;; 1 STX minimum
(define-constant status-pending "pending")
(define-constant status-approved "approved")
(define-constant status-rejected "rejected")
(define-constant status-completed "completed")

;; DATA VARIABLES - State Management
(define-data-var next-program-identifier uint u0)
(define-data-var next-submission-identifier uint u0)

;; DATA MAPS - Core Data Structures

;; Environmental grant programs registry
(define-map environmental-programs
    uint
    {
        program-title: (string-ascii 50),
        program-details: (string-ascii 500),
        funding-per-project: uint,
        program-administrator: principal,
        accepting-applications: bool,
        total-contributed: uint,
        maximum-beneficiaries: uint,
        current-applicants: uint
    }
)

;; Project applications and submissions
(define-map project-submissions
    uint
    {
        program-identifier: uint,
        project-owner: principal,
        initiative-name: (string-ascii 100),
        initiative-details: (string-ascii 500),
        funding-requested: uint,
        submission-status: (string-ascii 20),
        reviewed-by: (optional principal),
        funds-disbursed: bool
    }
)

;; Program treasury balances
(define-map program-treasuries
    uint
    uint
)

;; User submission tracking (prevents duplicate applications)
(define-map applicant-submissions
    {applicant-address: principal, program-identifier: uint}
    uint
)

;; READ-ONLY FUNCTIONS - Query Interface

(define-read-only (fetch-program-details (program-identifier uint))
    (ok (map-get? environmental-programs program-identifier))
)

(define-read-only (fetch-submission-details (submission-identifier uint))
    (ok (map-get? project-submissions submission-identifier))
)

(define-read-only (fetch-program-treasury (program-identifier uint))
    (ok (default-to u0 (map-get? program-treasuries program-identifier)))
)

(define-read-only (check-existing-application 
    (applicant-address principal) 
    (program-identifier uint))
    (is-some (map-get? applicant-submissions 
        {applicant-address: applicant-address, program-identifier: program-identifier}))
)

(define-read-only (fetch-latest-program-id)
    (ok (var-get next-program-identifier))
)

(define-read-only (fetch-latest-submission-id)
    (ok (var-get next-submission-identifier))
)

(define-read-only (verify-program-administrator 
    (program-identifier uint) 
    (caller-address principal))
    (match (map-get? environmental-programs program-identifier)
        program-data (ok (is-eq caller-address (get program-administrator program-data)))
        (ok false)
    )
)

;; PRIVATE FUNCTIONS - Internal Utilities

(define-private (validate-positive-amount (amount-value uint))
    (> amount-value u0)
)

(define-private (is-platform-admin)
    (is-eq tx-sender platform-administrator)
)

(define-private (calculate-new-treasury-balance 
    (current-balance uint) 
    (contribution-amount uint))
    (+ current-balance contribution-amount)
)

(define-private (validate-string-input (input-string (string-ascii 500)))
    (> (len input-string) u0)
)

(define-private (validate-program-title (title-string (string-ascii 50)))
    (and 
        (> (len title-string) u0)
        (<= (len title-string) u50)
    )
)

(define-private (validate-initiative-name (name-string (string-ascii 100)))
    (and 
        (> (len name-string) u0)
        (<= (len name-string) u100)
    )
)

;; PUBLIC FUNCTIONS - Grant Program Management

;; Initialize new environmental grant program
(define-public (establish-grant-program 
    (program-title (string-ascii 50))
    (program-details (string-ascii 500))
    (funding-per-project uint)
    (maximum-beneficiaries uint))
    (let
        (
            (new-program-id (+ (var-get next-program-identifier) u1))
            (validated-title program-title)
            (validated-details program-details)
        )
        ;; Validate input parameters
        (asserts! (validate-program-title program-title) ERR-INVALID-PARAMETER)
        (asserts! (validate-string-input program-details) ERR-INVALID-PARAMETER)
        (asserts! (validate-positive-amount funding-per-project) ERR-INVALID-PARAMETER)
        (asserts! (validate-positive-amount maximum-beneficiaries) ERR-INVALID-PARAMETER)
        (asserts! (>= funding-per-project minimum-grant-amount) ERR-INVALID-PARAMETER)
        
        ;; Create new program entry
        (map-set environmental-programs new-program-id
            {
                program-title: validated-title,
                program-details: validated-details,
                funding-per-project: funding-per-project,
                program-administrator: tx-sender,
                accepting-applications: true,
                total-contributed: u0,
                maximum-beneficiaries: maximum-beneficiaries,
                current-applicants: u0
            }
        )
        
        ;; Initialize treasury
        (map-set program-treasuries new-program-id u0)
        (var-set next-program-identifier new-program-id)
        (ok new-program-id)
    )
)

;; Contribute funds to grant program treasury
(define-public (contribute-to-program 
    (program-identifier uint) 
    (contribution-amount uint))
    (let
        (
            (program-data (unwrap! (map-get? environmental-programs program-identifier) 
                ERR-RESOURCE-NOT-FOUND))
            (current-treasury (default-to u0 (map-get? program-treasuries program-identifier)))
            (updated-treasury (calculate-new-treasury-balance current-treasury contribution-amount))
        )
        ;; Validate contribution
        (asserts! (validate-positive-amount contribution-amount) ERR-INVALID-PARAMETER)
        (asserts! (get accepting-applications program-data) ERR-PROGRAM-DISABLED)
        
        ;; Transfer funds to contract
        (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
        
        ;; Update treasury and program records
        (map-set program-treasuries program-identifier updated-treasury)
        (map-set environmental-programs program-identifier
            (merge program-data {
                total-contributed: (+ (get total-contributed program-data) contribution-amount)
            })
        )
        (ok true)
    )
)

;; Update program availability status
(define-public (modify-program-status (program-identifier uint))
    (let
        (
            (program-data (unwrap! (map-get? environmental-programs program-identifier) 
                ERR-RESOURCE-NOT-FOUND))
        )
        ;; Verify administrator permissions
        (asserts! (is-eq tx-sender (get program-administrator program-data)) 
            ERR-UNAUTHORIZED-ACCESS)
        
        ;; Toggle status
        (map-set environmental-programs program-identifier
            (merge program-data {
                accepting-applications: (not (get accepting-applications program-data))
            })
        )
        (ok true)
    )
)

;; Recover unused program funds
(define-public (reclaim-program-funds (program-identifier uint))
    (let
        (
            (program-data (unwrap! (map-get? environmental-programs program-identifier) 
                ERR-RESOURCE-NOT-FOUND))
            (treasury-balance (default-to u0 (map-get? program-treasuries program-identifier)))
        )
        ;; Verify permissions and conditions
        (asserts! (is-eq tx-sender (get program-administrator program-data)) 
            ERR-UNAUTHORIZED-ACCESS)
        (asserts! (not (get accepting-applications program-data)) ERR-PROGRAM-DISABLED)
        (asserts! (validate-positive-amount treasury-balance) ERR-INSUFFICIENT-BALANCE)
        
        ;; Transfer funds back to administrator
        (try! (as-contract (stx-transfer? treasury-balance tx-sender 
            (get program-administrator program-data))))
        
        ;; Reset treasury
        (map-set program-treasuries program-identifier u0)
        (ok treasury-balance)
    )
)

;; PUBLIC FUNCTIONS - Application Management

;; Submit project application for grant
(define-public (submit-project-application
    (program-identifier uint)
    (initiative-name (string-ascii 100))
    (initiative-details (string-ascii 500))
    (funding-requested uint))
    (let
        (
            (program-data (unwrap! (map-get? environmental-programs program-identifier) 
                ERR-RESOURCE-NOT-FOUND))
            (new-submission-id (+ (var-get next-submission-identifier) u1))
            (validated-name initiative-name)
            (validated-details initiative-details)
        )
        ;; Validate application eligibility
        (asserts! (validate-initiative-name initiative-name) ERR-INVALID-PARAMETER)
        (asserts! (validate-string-input initiative-details) ERR-INVALID-PARAMETER)
        (asserts! (get accepting-applications program-data) ERR-PROGRAM-DISABLED)
        (asserts! (not (check-existing-application tx-sender program-identifier)) 
            ERR-DUPLICATE-APPLICATION)
        (asserts! (validate-positive-amount funding-requested) ERR-INVALID-PARAMETER)
        (asserts! (<= funding-requested (get funding-per-project program-data)) 
            ERR-INVALID-PARAMETER)
        (asserts! (< (get current-applicants program-data) 
            (get maximum-beneficiaries program-data)) ERR-INVALID-PARAMETER)
        
        ;; Create submission record
        (map-set project-submissions new-submission-id
            {
                program-identifier: program-identifier,
                project-owner: tx-sender,
                initiative-name: validated-name,
                initiative-details: validated-details,
                funding-requested: funding-requested,
                submission-status: status-pending,
                reviewed-by: none,
                funds-disbursed: false
            }
        )
        
        ;; Track applicant submission
        (map-set applicant-submissions 
            {applicant-address: tx-sender, program-identifier: program-identifier} 
            new-submission-id)
        
        ;; Update program applicant count
        (map-set environmental-programs program-identifier
            (merge program-data {
                current-applicants: (+ (get current-applicants program-data) u1)
            })
        )
        
        (var-set next-submission-identifier new-submission-id)
        (ok new-submission-id)
    )
)

;; Grant administrator approves application
(define-public (authorize-submission (submission-identifier uint))
    (let
        (
            (submission-data (unwrap! (map-get? project-submissions submission-identifier) 
                ERR-RESOURCE-NOT-FOUND))
            (program-data (unwrap! (map-get? environmental-programs 
                (get program-identifier submission-data)) ERR-RESOURCE-NOT-FOUND))
            (treasury-balance (default-to u0 (map-get? program-treasuries 
                (get program-identifier submission-data))))
        )
        ;; Verify permissions and status
        (asserts! (is-eq tx-sender (get program-administrator program-data)) 
            ERR-PERMISSION-DENIED)
        (asserts! (is-eq (get submission-status submission-data) status-pending) 
            ERR-INVALID-STATUS)
        (asserts! (>= treasury-balance (get funding-requested submission-data)) 
            ERR-INSUFFICIENT-BALANCE)
        
        ;; Update submission status
        (map-set project-submissions submission-identifier
            (merge submission-data {
                submission-status: status-approved,
                reviewed-by: (some tx-sender)
            })
        )
        (ok true)
    )
)

;; Grant administrator rejects application
(define-public (decline-submission (submission-identifier uint))
    (let
        (
            (submission-data (unwrap! (map-get? project-submissions submission-identifier) 
                ERR-RESOURCE-NOT-FOUND))
            (program-data (unwrap! (map-get? environmental-programs 
                (get program-identifier submission-data)) ERR-RESOURCE-NOT-FOUND))
        )
        ;; Verify permissions and status
        (asserts! (is-eq tx-sender (get program-administrator program-data)) 
            ERR-PERMISSION-DENIED)
        (asserts! (is-eq (get submission-status submission-data) status-pending) 
            ERR-INVALID-STATUS)
        
        ;; Update submission status
        (map-set project-submissions submission-identifier
            (merge submission-data {submission-status: status-rejected})
        )
        (ok true)
    )
)

;; Beneficiary claims approved grant funds
(define-public (withdraw-approved-funds (submission-identifier uint))
    (let
        (
            (submission-data (unwrap! (map-get? project-submissions submission-identifier) 
                ERR-RESOURCE-NOT-FOUND))
            (program-id (get program-identifier submission-data))
            (treasury-balance (default-to u0 (map-get? program-treasuries program-id)))
            (disbursement-amount (get funding-requested submission-data))
        )
        ;; Verify permissions and conditions
        (asserts! (is-eq tx-sender (get project-owner submission-data)) 
            ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get submission-status submission-data) status-approved) 
            ERR-INVALID-STATUS)
        (asserts! (not (get funds-disbursed submission-data)) ERR-ALREADY-PROCESSED)
        (asserts! (>= treasury-balance disbursement-amount) ERR-INSUFFICIENT-BALANCE)
        
        ;; Disburse funds to project owner
        (try! (as-contract (stx-transfer? disbursement-amount tx-sender 
            (get project-owner submission-data))))
        
        ;; Update treasury and submission records
        (map-set program-treasuries program-id (- treasury-balance disbursement-amount))
        (map-set project-submissions submission-identifier
            (merge submission-data {
                funds-disbursed: true,
                submission-status: status-completed
            })
        )
        (ok true)
    )
)