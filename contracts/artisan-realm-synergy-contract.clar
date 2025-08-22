;; Artisan Realm - Synergy Space 
;; A decentralized platform for creative professionals to share specialized workspaces

;; =============================================================================
;; PLATFORM GOVERNANCE CONSTANTS
;; =============================================================================

;; Contract administrator with special privileges
(define-constant protocol-steward tx-sender)

;; System response codes
(define-constant feedback-unauthorized-access (err u100))
(define-constant feedback-insufficient-allocation (err u101))
(define-constant feedback-booking-rejected (err u102))
(define-constant feedback-compensation-invalid (err u103))
(define-constant feedback-session-length-invalid (err u104))
(define-constant feedback-percentage-out-of-bounds (err u105))
(define-constant feedback-compensation-return-failed (err u106))
(define-constant feedback-circular-reference (err u107))
(define-constant feedback-quota-exceeded (err u108))
(define-constant feedback-invalid-quota (err u109))
(define-constant feedback-already-in-session (err u110))
(define-constant feedback-allocation-depleted (err u111))
(define-constant feedback-access-missing (err u112))
(define-constant feedback-early-exit-disabled (err u113))
(define-constant feedback-system-locked (err u116))
(define-constant feedback-already-locked (err u117))
(define-constant feedback-already-unlocked (err u118))
(define-constant feedback-invalid-distribution (err u119))
(define-constant feedback-distribution-failed (err u120))
(define-constant feedback-empty-distribution (err u121))
(define-constant feedback-member-limit-reached (err u122))

;; =============================================================================
;; STATE VARIABLES
;; =============================================================================

;; Core economic parameters
(define-data-var hourly-token-rate uint u500)
(define-data-var individual-allocation-ceiling uint u100)
(define-data-var facilitator-fee-percentage uint u5)
(define-data-var early-termination-recovery-rate uint u90)
(define-data-var ecosystem-capacity-ceiling uint u10000)
(define-data-var utilized-capacity uint u0)

;; Circuit breaker mechanism
(define-data-var system-emergency-shutdown bool false)

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; Member allocation ledger
(define-map member-allocation-registry principal uint)

;; Member token balances
(define-map member-token-vault principal uint)

;; Shared space offerings
(define-map offered-creative-spaces {craftsperson: principal} {duration: uint, compensation: uint})

;; Active usage tracking
(define-map active-space-utilization {craftsperson: principal} {commencement: uint, duration: uint, in-progress: bool})

;; =============================================================================
;; INTERNAL UTILITY FUNCTIONS
;; =============================================================================

;; Calculates the platform development contribution from a given amount
(define-private (derive-facilitator-contribution (token-amount uint))
  (/ (* token-amount (var-get facilitator-fee-percentage)) u100))

;; Calculates the refundable amount after early termination
(define-private (calculate-recoverable-tokens (duration uint))
  (/ (* duration (var-get hourly-token-rate) (var-get early-termination-recovery-rate)) u100))

;; Updates the platform capacity tracking
(define-private (adjust-ecosystem-capacity (duration-change int))
  (let (
    (current-utilization (var-get utilized-capacity))
    (adjusted-utilization (if (< duration-change 0)
                         (if (>= current-utilization (to-uint (- 0 duration-change)))
                             (- current-utilization (to-uint (- 0 duration-change)))
                             u0)
                         (+ current-utilization (to-uint duration-change))))
  )
    (asserts! (<= adjusted-utilization (var-get ecosystem-capacity-ceiling)) feedback-quota-exceeded)
    (var-set utilized-capacity adjusted-utilization)
    (ok true)))

;; Security check for distribution operations
(define-constant max-distribution-recipients u20)

;; Securely transfers time allocation to a single recipient
(define-private (execute-singular-allocation-transfer (recipient principal) (duration uint))
  (let (
    (distributor-balance (default-to u0 (map-get? member-allocation-registry tx-sender)))
    (recipient-balance (default-to u0 (map-get? member-allocation-registry recipient)))
    (post-transfer-balance (+ recipient-balance duration))
  )
    ;; Verify recipient is not distributor
    (if (is-eq tx-sender recipient)
        (err feedback-circular-reference)
        ;; Verify duration > 0
        (if (<= duration u0)
            (err feedback-session-length-invalid)
            ;; Verify recipient won't exceed maximum
            (if (> post-transfer-balance (var-get individual-allocation-ceiling))
                (err feedback-quota-exceeded)
                ;; All checks passed, transfer the hours
                (begin
                  (map-set member-allocation-registry recipient post-transfer-balance)
                  (ok true)))))))

;; =============================================================================
;; CORE PLATFORM FUNCTIONS
;; =============================================================================

;; Member acquires creative space time
;; Allows members to purchase time allocation by transferring tokens
;; Records the purchase in the member's allocation registry
(define-public (acquire-creative-time (duration uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (token-requirement (* duration (var-get hourly-token-rate)))
      (current-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
      (updated-allocation (+ current-allocation duration))
      (steward-token-balance (default-to u0 (map-get? member-token-vault protocol-steward)))
    )
      (asserts! (> duration u0) feedback-session-length-invalid)
      (asserts! (<= updated-allocation (var-get individual-allocation-ceiling)) feedback-quota-exceeded)

      ;; Process token transfer and update allocation records
      (try! (stx-transfer? token-requirement tx-sender protocol-steward))
      (try! (adjust-ecosystem-capacity (to-int duration)))
      (map-set member-allocation-registry tx-sender updated-allocation)
      (map-set member-token-vault protocol-steward (+ steward-token-balance token-requirement))

      (ok true))))

;; Member shares available creative time
;; Allows members to offer their time allocation for others to utilize
;; Updates the offering registry with availability and pricing
(define-public (share-creative-time (duration uint) (compensation uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (member-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
      (current-offering (default-to {duration: u0, compensation: u0} (map-get? offered-creative-spaces {craftsperson: tx-sender})))
      (updated-offering (+ duration (get duration current-offering)))
    )
      (asserts! (> duration u0) feedback-session-length-invalid)
      (asserts! (> compensation u0) feedback-compensation-invalid)
      (asserts! (>= member-allocation updated-offering) feedback-insufficient-allocation)
      (try! (adjust-ecosystem-capacity (to-int duration)))
      (map-set offered-creative-spaces {craftsperson: tx-sender} {duration: updated-offering, compensation: compensation})
      (ok true))))

;; Reserve another member's shared creative space
;; Allows members to book time from available offerings
;; Handles token transfers between parties with platform fee
(define-public (reserve-shared-space (provider principal) (duration uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (offering-data (default-to {duration: u0, compensation: u0} (map-get? offered-creative-spaces {craftsperson: provider})))
      (booking-cost (* duration (get compensation offering-data)))
      (platform-fee (derive-facilitator-contribution booking-cost))
      (total-cost (+ booking-cost platform-fee))
      (provider-allocation (default-to u0 (map-get? member-allocation-registry provider)))
      (booker-token-balance (default-to u0 (map-get? member-token-vault tx-sender)))
      (provider-token-balance (default-to u0 (map-get? member-token-vault provider)))
      (steward-token-balance (default-to u0 (map-get? member-token-vault protocol-steward)))
    )
      (asserts! (not (is-eq tx-sender provider)) feedback-circular-reference)
      (asserts! (> duration u0) feedback-session-length-invalid)
      (asserts! (>= (get duration offering-data) duration) feedback-insufficient-allocation)
      (asserts! (>= provider-allocation duration) feedback-insufficient-allocation)
      (asserts! (>= booker-token-balance total-cost) feedback-insufficient-allocation)

      ;; Update provider's allocation and offering record
      (map-set member-allocation-registry provider (- provider-allocation duration))
      (map-set offered-creative-spaces {craftsperson: provider} 
               {duration: (- (get duration offering-data) duration), compensation: (get compensation offering-data)})

      ;; Update token balances
      (map-set member-token-vault tx-sender (- booker-token-balance total-cost))
      (map-set member-allocation-registry tx-sender (+ (default-to u0 (map-get? member-allocation-registry tx-sender)) duration))
      (map-set member-token-vault provider (+ provider-token-balance booking-cost))
      (map-set member-token-vault protocol-steward (+ steward-token-balance platform-fee))

      (ok true))))

;; Request partial refund for unused time
;; Allows members to reclaim tokens for unused time allocation
;; Calculates refund amount based on platform policy
(define-public (request-allocation-refund (duration uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (member-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
      (refund-amount (calculate-recoverable-tokens duration))
      (steward-token-balance (default-to u0 (map-get? member-token-vault protocol-steward)))
    )
      (asserts! (> duration u0) feedback-session-length-invalid)
      (asserts! (>= member-allocation duration) feedback-insufficient-allocation)
      (asserts! (>= steward-token-balance refund-amount) feedback-compensation-return-failed)

      ;; Update member's allocation balance
      (map-set member-allocation-registry tx-sender (- member-allocation duration))

      ;; Process refund
      (map-set member-token-vault tx-sender (+ (default-to u0 (map-get? member-token-vault tx-sender)) refund-amount))
      (map-set member-token-vault protocol-steward (- steward-token-balance refund-amount))

      (ok true))))

;; Withdraw accumulated tokens
;; Allows members to transfer tokens from platform balance to their wallet
;; Handles secure token transfer from contract to member
(define-public (extract-accrued-tokens (amount uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (member-balance (default-to u0 (map-get? member-token-vault tx-sender)))
    )
      (asserts! (> amount u0) feedback-compensation-invalid)
      (asserts! (>= member-balance amount) feedback-insufficient-allocation)

      ;; Update member's token balance and transfer tokens
      (map-set member-token-vault tx-sender (- member-balance amount))
      (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))

      (ok true))))

;; Reallocate creative time between members
;; Allows members to transfer their allocation to another member
;; Handles record-keeping of time allocation changes
(define-public (reallocate-creative-time (recipient principal) (duration uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (distributor-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
      (recipient-allocation (default-to u0 (map-get? member-allocation-registry recipient)))
      (post-transfer-allocation (+ recipient-allocation duration))
    )
      (asserts! (not (is-eq tx-sender recipient)) feedback-circular-reference)
      (asserts! (> duration u0) feedback-session-length-invalid)
      (asserts! (>= distributor-allocation duration) feedback-insufficient-allocation)
      (asserts! (<= post-transfer-allocation (var-get individual-allocation-ceiling)) feedback-quota-exceeded)

      ;; Update allocation records
      (map-set member-allocation-registry tx-sender (- distributor-allocation duration))
      (map-set member-allocation-registry recipient post-transfer-allocation)

      (ok true))))

;; Revoke shared space offering
;; Allows members to withdraw their space from the sharing marketplace
;; Returns time allocation to the member's personal balance
(define-public (revoke-shared-space-offering)
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (offering-data (default-to {duration: u0, compensation: u0} (map-get? offered-creative-spaces {craftsperson: tx-sender})))
      (offered-duration (get duration offering-data))
      (member-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
    )
      ;; Check if member has any offered space
      (asserts! (> offered-duration u0) feedback-insufficient-allocation)

      ;; Remove the offering entry
      (map-delete offered-creative-spaces {craftsperson: tx-sender})


      (ok true))))

;; Initiate creative space session
;; Records when a member begins using their allocated time
;; Updates tracking system for active space utilization
(define-public (initiate-space-session (duration uint))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (current-block-time (unwrap-panic (get-block-info? time u0)))
      (member-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
      (session-status (default-to {commencement: u0, duration: u0, in-progress: false} 
                                (map-get? active-space-utilization {craftsperson: tx-sender})))
    )
      ;; Ensure member has sufficient allocation
      (asserts! (>= member-allocation duration) feedback-insufficient-allocation)

      ;; Ensure member is not already in session
      (asserts! (not (get in-progress session-status)) feedback-already-in-session)

      ;; Reduce member's allocation balance
      (map-set member-allocation-registry tx-sender (- member-allocation duration))

      ;; Record session initiation
      (map-set active-space-utilization {craftsperson: tx-sender} 
               {commencement: current-block-time, duration: duration, in-progress: true})

      (ok true))))

;; Conclude creative space session
;; Records when a member completes using their allocated time
;; Optionally returns unused time to member's allocation
(define-public (conclude-space-session (reclaim-unused-time bool))
  (begin
    ;; Safety check: ensure system is operational
    (asserts! (not (var-get system-emergency-shutdown)) feedback-system-locked)

    (let (
      (current-block-time (unwrap-panic (get-block-info? time u0)))
      (session-data (default-to {commencement: u0, duration: u0, in-progress: false} 
                              (map-get? active-space-utilization {craftsperson: tx-sender})))
      (session-start (get commencement session-data))
      (scheduled-duration (get duration session-data))
      (session-active (get in-progress session-data))
      (elapsed-seconds (- current-block-time session-start))
      (elapsed-hours (/ elapsed-seconds u3600)) ;; Convert seconds to hours
      (unused-time (if (< elapsed-hours scheduled-duration)
                        (- scheduled-duration elapsed-hours)
                        u0))
    )
      ;; Ensure member is currently in session
      (asserts! session-active feedback-access-missing)

      ;; Mark session as concluded
      (map-set active-space-utilization {craftsperson: tx-sender} 
               {commencement: u0, duration: u0, in-progress: false})

      ;; Return unused time if requested and available
      (if (and reclaim-unused-time (> unused-time u0))
          (let (
              (current-allocation (default-to u0 (map-get? member-allocation-registry tx-sender)))
          )
            (map-set member-allocation-registry tx-sender (+ current-allocation unused-time))
            (ok unused-time))
          (ok u0))
    )))

;; =============================================================================
;; PLATFORM ADMINISTRATION FUNCTIONS
;; =============================================================================

;; Update platform parameters
;; Only platform steward can modify economic parameters
;; Allows adjustments to rates, fees, and capacity limits
(define-public (modify-platform-parameters (new-rate (optional uint)) 
                                          (new-fee-percentage (optional uint))
                                          (new-recovery-rate (optional uint))
                                          (new-individual-ceiling (optional uint))
                                          (new-ecosystem-ceiling (optional uint)))
  (begin
    (asserts! (is-eq tx-sender protocol-steward) feedback-unauthorized-access)

    ;; Update hourly rate if provided
    (if (is-some new-rate)
        (let ((rate (unwrap! new-rate feedback-compensation-invalid)))
          (asserts! (> rate u0) feedback-compensation-invalid)
          (var-set hourly-token-rate rate))
        true)

    ;; Update fee percentage if provided
    (if (is-some new-fee-percentage)
        (let ((percentage (unwrap! new-fee-percentage feedback-percentage-out-of-bounds)))
          (asserts! (<= percentage u20) feedback-percentage-out-of-bounds) ;; Fee capped at 20%
          (var-set facilitator-fee-percentage percentage))
        true)

    ;; Update recovery rate if provided
    (if (is-some new-recovery-rate)
        (let ((rate (unwrap! new-recovery-rate feedback-percentage-out-of-bounds)))
          (asserts! (<= rate u100) feedback-percentage-out-of-bounds) ;; Recovery rate capped at 100%
          (var-set early-termination-recovery-rate rate))
        true)

    ;; Update individual allocation ceiling if provided
    (if (is-some new-individual-ceiling)
        (let ((ceiling (unwrap! new-individual-ceiling feedback-invalid-quota)))
          (asserts! (> ceiling u0) feedback-invalid-quota)
          (var-set individual-allocation-ceiling ceiling))
        true)

    ;; Update ecosystem capacity ceiling if provided
    (if (is-some new-ecosystem-ceiling)
        (let ((ceiling (unwrap! new-ecosystem-ceiling feedback-invalid-quota)))
          (asserts! (>= ceiling (var-get utilized-capacity)) feedback-invalid-quota)
          (var-set ecosystem-capacity-ceiling ceiling))
        true)

    (ok true)))

;; Emergency protocol circuit breaker
;; Allows steward to suspend platform operations
;; Used for security incidents or critical maintenance
(define-public (activate-emergency-shutdown)
  (begin
    ;; Only platform steward can activate shutdown
    (asserts! (is-eq tx-sender protocol-steward) feedback-unauthorized-access)

    ;; Ensure platform is not already in shutdown state
    (asserts! (not (var-get system-emergency-shutdown)) feedback-already-locked)

    ;; Set platform state to emergency shutdown
    (var-set system-emergency-shutdown true)

    ;; Return success
    (ok true)))

;; Resume platform operations after emergency
;; Allows steward to restore normal functionality
;; Used after resolving security incidents or maintenance
(define-public (restore-platform-operations)
  (begin
    ;; Only platform steward can restore operations
    (asserts! (is-eq tx-sender protocol-steward) feedback-unauthorized-access)

    ;; Ensure platform is currently in shutdown state
    (asserts! (var-get system-emergency-shutdown) feedback-already-unlocked)

    ;; Set platform state to operational
    (var-set system-emergency-shutdown false)

    ;; Return success
    (ok true)))

;; =============================================================================
;; ADVANCED PLATFORM FEATURES
;; =============================================================================

;; Helper function for bulk distribution - adds up total duration
(define-private (add-duration-from-recipients (item {recipient: principal, duration: uint}) (acc uint))
  (+ acc (get duration item)))

;; Helper function for bulk distribution - processes individual recipient
(define-private (process-allocation-recipient (item {recipient: principal, duration: uint}))
  (let (
    (recipient (get recipient item))
    (duration (get duration item))
    (current-allocation (default-to u0 (map-get? member-allocation-registry recipient)))
    (new-allocation (+ current-allocation duration))
  )
    ;; Skip if recipient is sender or duration is invalid
    (if (or (is-eq recipient tx-sender) (<= duration u0) (> new-allocation (var-get individual-allocation-ceiling)))
        false
        (begin
          (map-set member-allocation-registry recipient new-allocation)
          true))))

