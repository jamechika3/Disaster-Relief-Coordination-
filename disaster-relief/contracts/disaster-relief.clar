;; Disaster Relief Coordination Smart Contract
;; Emergency response coordination with token incentives

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-funds (err u101))
(define-constant err-invalid-disaster (err u102))
(define-constant err-disaster-not-found (err u103))
(define-constant err-disaster-closed (err u104))
(define-constant err-task-not-found (err u105))
(define-constant err-task-completed (err u106))
(define-constant err-not-authorized (err u107))
(define-constant err-invalid-verification (err u108))
(define-constant err-reward-claimed (err u109))
(define-constant err-insufficient-reputation (err u110))
(define-constant err-invalid-priority (err u111))

;; Contract configuration
(define-data-var next-disaster-id uint u1)
(define-data-var next-task-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var contract-balance uint u0)
(define-data-var emergency-fund uint u0)
(define-data-var min-coordinator-reputation uint u100)

;; Disaster severity levels
(define-constant severity-low u1)
(define-constant severity-medium u2)
(define-constant severity-high u3)
(define-constant severity-critical u4)

;; Task priorities  
(define-constant priority-low u1)
(define-constant priority-medium u2)
(define-constant priority-high u3)
(define-constant priority-urgent u4)

;; Disaster information
(define-map disasters
  { disaster-id: uint }
  {
    title: (string-ascii 128),
    description: (string-ascii 512),
    location: (string-ascii 128),
    severity: uint, ;; 1-4 scale
    coordinator: principal,
    creation-block: uint,
    status: (string-ascii 16), ;; "active", "closed", "resolved"
    total-funding: uint,
    total-tasks: uint,
    completed-tasks: uint,
    active-volunteers: uint,
    estimated-people-affected: uint,
    verified: bool
  }
)

;; Relief tasks
(define-map relief-tasks
  { task-id: uint }
  {
    disaster-id: uint,
    title: (string-ascii 128),
    description: (string-ascii 512),
    task-type: (string-ascii 32), ;; "rescue", "medical", "supply", "logistics", "cleanup"
    priority: uint, ;; 1-4 scale
    reward-amount: uint,
    required-volunteers: uint,
    assigned-volunteers: uint,
    coordinator: principal,
    creation-block: uint,
    completion-block: (optional uint),
    status: (string-ascii 16), ;; "open", "assigned", "in-progress", "completed", "verified"
    location: (string-ascii 128),
    skills-required: (string-ascii 128),
    estimated-duration: uint ;; in blocks
  }
)

;; Volunteer profiles
(define-map volunteers
  { volunteer-id: principal }
  {
    name: (string-ascii 64),
    skills: (string-ascii 256),
    location: (string-ascii 128),
    reputation-score: uint,
    total-tasks-completed: uint,
    total-hours-served: uint,
    total-rewards-earned: uint,
    verification-level: uint, ;; 1-5 trust level
    emergency-contact: (string-ascii 128),
    availability-status: (string-ascii 16), ;; "available", "busy", "unavailable"
    registration-block: uint
  }
)

;; Task assignments
(define-map task-assignments
  { task-id: uint, volunteer: principal }
  {
    assigned-block: uint,
    completion-block: (optional uint),
    hours-logged: uint,
    performance-rating: (optional uint), ;; 1-5 scale
    reward-claimed: bool,
    status: (string-ascii 16), ;; "assigned", "in-progress", "completed", "verified"
    notes: (string-ascii 256)
  }
)

;; Donations tracking
(define-map donations
  { donor: principal, disaster-id: uint, donation-block: uint }
  {
    amount: uint,
    purpose: (string-ascii 128),
    matched-amount: uint,
    tax-receipt-id: (string-ascii 64)
  }
)

;; Resource requests
(define-map resource-requests
  { request-id: uint }
  {
    disaster-id: uint,
    resource-type: (string-ascii 64), ;; "water", "food", "medical", "shelter", "transport"
    quantity-needed: uint,
    urgency: uint, ;; 1-4 scale  
    location: (string-ascii 128),
    requestor: principal,
    fulfilled: bool,
    fulfillment-details: (string-ascii 256)
  }
)

;; Coordinator certifications
(define-map coordinator-certifications
  { coordinator: principal }
  {
    certification-level: uint, ;; 1-5 scale
    specializations: (string-ascii 256),
    disasters-managed: uint,
    success-rate: uint, ;; basis points (9500 = 95%)
    last-certification-block: uint,
    certification-authority: principal
  }
)

;; Global statistics
(define-data-var total-disasters uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var total-donations uint u0)
(define-data-var total-tasks-completed uint u0)
(define-data-var total-people-helped uint u0)

;; Helper functions

(define-private (validate-severity (severity uint))
  (and (>= severity severity-low) (<= severity severity-critical))
)

(define-private (validate-priority (priority uint))
  (and (>= priority priority-low) (<= priority priority-urgent))
)

(define-private (calculate-task-reward (priority uint) (severity uint) (base-amount uint))
  (let (
    (priority-multiplier (if (is-eq priority priority-urgent)
                          u200 ;; 2x for urgent
                          (if (is-eq priority priority-high)
                            u150 ;; 1.5x for high
                            u100))) ;; 1x for normal
    (severity-multiplier (if (is-eq severity severity-critical)
                          u200 ;; 2x for critical
                          (if (is-eq severity severity-high)
                            u150 ;; 1.5x for high
                            u100))) ;; 1x for normal
  )
    (/ (* (* base-amount priority-multiplier) severity-multiplier) u10000)
  )
)

(define-private (update-volunteer-stats (volunteer principal) (hours uint) (reward uint) (rating uint))
  (let ((current-stats (default-to
    {
      name: "",
      skills: "",
      location: "",
      reputation-score: u0,
      total-tasks-completed: u0,
      total-hours-served: u0,
      total-rewards-earned: u0,
      verification-level: u1,
      emergency-contact: "",
      availability-status: "available",
      registration-block: stacks-block-height
    }
    (map-get? volunteers { volunteer-id: volunteer })
  )))
    (let (
      (new-tasks (+ (get total-tasks-completed current-stats) u1))
      (new-hours (+ (get total-hours-served current-stats) hours))
      (new-rewards (+ (get total-rewards-earned current-stats) reward))
      (old-reputation (get reputation-score current-stats))
      (new-reputation (+ old-reputation (/ (* rating u10) new-tasks)))
    )
      (map-set volunteers
        { volunteer-id: volunteer }
        (merge current-stats {
          total-tasks-completed: new-tasks,
          total-hours-served: new-hours,
          total-rewards-earned: new-rewards,
          reputation-score: new-reputation
        })
      )
    )
  )
)

;; Public functions

;; Register as volunteer
(define-public (register-volunteer 
  (name (string-ascii 64))
  (skills (string-ascii 256))
  (location (string-ascii 128))
  (emergency-contact (string-ascii 128))
)
  (begin
    (map-set volunteers
      { volunteer-id: tx-sender }
      {
        name: name,
        skills: skills,
        location: location,
        reputation-score: u50, ;; Starting reputation
        total-tasks-completed: u0,
        total-hours-served: u0,
        total-rewards-earned: u0,
        verification-level: u1,
        emergency-contact: emergency-contact,
        availability-status: "available",
        registration-block: stacks-block-height
      }
    )
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok true)
  )
)

;; Report new disaster (coordinators only)
(define-public (report-disaster
  (title (string-ascii 128))
  (description (string-ascii 512))
  (location (string-ascii 128))
  (severity uint)
  (estimated-people-affected uint)
)
  (let (
    (disaster-id (var-get next-disaster-id))
    (coordinator-cert (map-get? coordinator-certifications { coordinator: tx-sender }))
  )
    ;; Validation
    (asserts! (validate-severity severity) err-invalid-disaster)
    (asserts! (is-some coordinator-cert) err-not-authorized)
    
    ;; Create disaster record
    (map-set disasters
      { disaster-id: disaster-id }
      {
        title: title,
        description: description,
        location: location,
        severity: severity,
        coordinator: tx-sender,
        creation-block: stacks-block-height,
        status: "active",
        total-funding: u0,
        total-tasks: u0,
        completed-tasks: u0,
        active-volunteers: u0,
        estimated-people-affected: estimated-people-affected,
        verified: false
      }
    )
    
    ;; Update contract state
    (var-set next-disaster-id (+ disaster-id u1))
    (var-set total-disasters (+ (var-get total-disasters) u1))
    (var-set total-people-helped (+ (var-get total-people-helped) estimated-people-affected))
    
    (ok disaster-id)
  )
)

;; Create relief task
(define-public (create-relief-task
  (disaster-id uint)
  (title (string-ascii 128))
  (description (string-ascii 512))
  (task-type (string-ascii 32))
  (priority uint)
  (required-volunteers uint)
  (location (string-ascii 128))
  (skills-required (string-ascii 128))
  (estimated-duration uint)
)
  (let (
    (task-id (var-get next-task-id))
    (disaster-data (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-disaster-not-found))
    (base-reward u5000000) ;; 5 STX base reward
  )
    ;; Validation
    (asserts! (is-eq (get status disaster-data) "active") err-disaster-closed)
    (asserts! (validate-priority priority) err-invalid-priority)
    (asserts! (or (is-eq tx-sender (get coordinator disaster-data)) (is-eq tx-sender contract-owner)) err-not-authorized)
    
    (let (
      (reward-amount (calculate-task-reward priority (get severity disaster-data) base-reward))
    )
      ;; Create task
      (map-set relief-tasks
        { task-id: task-id }
        {
          disaster-id: disaster-id,
          title: title,
          description: description,
          task-type: task-type,
          priority: priority,
          reward-amount: reward-amount,
          required-volunteers: required-volunteers,
          assigned-volunteers: u0,
          coordinator: tx-sender,
          creation-block: stacks-block-height,
          completion-block: none,
          status: "open",
          location: location,
          skills-required: skills-required,
          estimated-duration: estimated-duration
        }
      )
      
      ;; Update disaster statistics
      (map-set disasters
        { disaster-id: disaster-id }
        (merge disaster-data {
          total-tasks: (+ (get total-tasks disaster-data) u1)
        })
      )
      
      ;; Update contract state
      (var-set next-task-id (+ task-id u1))
      
      (ok task-id)
    )
  )
)

;; Volunteer for task
(define-public (volunteer-for-task (task-id uint))
  (let (
    (task-data (unwrap! (map-get? relief-tasks { task-id: task-id }) err-task-not-found))
    (volunteer-data (unwrap! (map-get? volunteers { volunteer-id: tx-sender }) err-not-authorized))
  )
    ;; Validation
    (asserts! (is-eq (get status task-data) "open") err-task-completed)
    (asserts! (< (get assigned-volunteers task-data) (get required-volunteers task-data)) err-task-completed)
    (asserts! (>= (get reputation-score volunteer-data) u25) err-insufficient-reputation)
    (asserts! (is-eq (get availability-status volunteer-data) "available") err-not-authorized)
    
    ;; Create assignment
    (map-set task-assignments
      { task-id: task-id, volunteer: tx-sender }
      {
        assigned-block: stacks-block-height,
        completion-block: none,
        hours-logged: u0,
        performance-rating: none,
        reward-claimed: false,
        status: "assigned",
        notes: ""
      }
    )
    
    ;; Update task
    (let ((new-assigned (+ (get assigned-volunteers task-data) u1)))
      (map-set relief-tasks
        { task-id: task-id }
        (merge task-data {
          assigned-volunteers: new-assigned,
          status: (if (>= new-assigned (get required-volunteers task-data)) "assigned" "open")
        })
      )
    )
    
    ;; Update volunteer status
    (map-set volunteers
      { volunteer-id: tx-sender }
      (merge volunteer-data { availability-status: "busy" })
    )
    
    (ok true)
  )
)

;; Complete task (volunteer reports completion)
(define-public (complete-task (task-id uint) (hours-worked uint))
  (let (
    (task-data (unwrap! (map-get? relief-tasks { task-id: task-id }) err-task-not-found))
    (assignment-data (unwrap! (map-get? task-assignments { task-id: task-id, volunteer: tx-sender }) err-not-authorized))
  )
    ;; Validation
    (asserts! (is-eq (get status assignment-data) "assigned") err-task-completed)
    (asserts! (> hours-worked u0) err-invalid-verification)
    
    ;; Update assignment
    (map-set task-assignments
      { task-id: task-id, volunteer: tx-sender }
      (merge assignment-data {
        completion-block: (some stacks-block-height),
        hours-logged: hours-worked,
        status: "completed"
      })
    )
    
    ;; Update volunteer availability
    (let ((volunteer-data (unwrap-panic (map-get? volunteers { volunteer-id: tx-sender }))))
      (map-set volunteers
        { volunteer-id: tx-sender }
        (merge volunteer-data { availability-status: "available" })
      )
    )
    
    (ok true)
  )
)

;; Verify task completion (coordinator)
(define-public (verify-task-completion (task-id uint) (volunteer principal) (rating uint))
  (let (
    (task-data (unwrap! (map-get? relief-tasks { task-id: task-id }) err-task-not-found))
    (assignment-data (unwrap! (map-get? task-assignments { task-id: task-id, volunteer: volunteer }) err-not-authorized))
  )
    ;; Validation
    (asserts! (is-eq tx-sender (get coordinator task-data)) err-not-authorized)
    (asserts! (is-eq (get status assignment-data) "completed") err-invalid-verification)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-verification)
    
    ;; Update assignment with rating
    (map-set task-assignments
      { task-id: task-id, volunteer: volunteer }
      (merge assignment-data {
        performance-rating: (some rating),
        status: "verified"
      })
    )
    
    ;; Pay reward if funds available
    (let (
      (reward-amount (get reward-amount task-data))
      (hours-worked (get hours-logged assignment-data))
    )
      (if (and (>= (var-get contract-balance) reward-amount) (not (get reward-claimed assignment-data)))
        (begin
          (try! (as-contract (stx-transfer? reward-amount tx-sender volunteer)))
          (var-set contract-balance (- (var-get contract-balance) reward-amount))
          (map-set task-assignments
            { task-id: task-id, volunteer: volunteer }
            (merge assignment-data { reward-claimed: true })
          )
          (update-volunteer-stats volunteer hours-worked reward-amount rating)
        )
        true
      )
    )
    
    ;; Check if all volunteers completed
    (let ((all-completed (check-all-volunteers-completed task-id)))
      (if all-completed
        (begin
          (map-set relief-tasks
            { task-id: task-id }
            (merge task-data {
              status: "completed",
              completion-block: (some stacks-block-height)
            })
          )
          (update-disaster-completion-stats (get disaster-id task-data))
        )
        true
      )
    )
    
    (ok true)
  )
)

;; Donate to disaster relief
(define-public (donate-to-disaster (disaster-id uint) (purpose (string-ascii 128)))
  (let (
    (disaster-data (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-disaster-not-found))
    (donation-amount (stx-get-balance tx-sender))
  )
    ;; Validation
    (asserts! (is-eq (get status disaster-data) "active") err-disaster-closed)
    (asserts! (> donation-amount u0) err-insufficient-funds)
    
    ;; Transfer donation
    (try! (stx-transfer? donation-amount tx-sender (as-contract tx-sender)))
    
    ;; Record donation
    (map-set donations
      { donor: tx-sender, disaster-id: disaster-id, donation-block: stacks-block-height }
      {
        amount: donation-amount,
        purpose: purpose,
        matched-amount: u0, ;; Could be enhanced with matching logic
        tax-receipt-id: ""
      }
    )
    
    ;; Update disaster funding
    (map-set disasters
      { disaster-id: disaster-id }
      (merge disaster-data {
        total-funding: (+ (get total-funding disaster-data) donation-amount)
      })
    )
    
    ;; Update contract state
    (var-set contract-balance (+ (var-get contract-balance) donation-amount))
    (var-set total-donations (+ (var-get total-donations) donation-amount))
    
    (ok donation-amount)
  )
)

;; Helper function to check if all volunteers completed task
(define-private (check-all-volunteers-completed (task-id uint))
  ;; Simplified - in practice would iterate through all assignments
  ;; For now, assume completed if any volunteer verified
  true
)

;; Helper function to update disaster completion statistics
(define-private (update-disaster-completion-stats (disaster-id uint))
  (match (map-get? disasters { disaster-id: disaster-id })
    some-disaster (begin
      (map-set disasters
        { disaster-id: disaster-id }
        (merge some-disaster {
          completed-tasks: (+ (get completed-tasks some-disaster) u1)
        })
      )
      (var-set total-tasks-completed (+ (var-get total-tasks-completed) u1))
    )
    false
  )
)

;; Read-only functions

;; Get disaster details
(define-read-only (get-disaster (disaster-id uint))
  (map-get? disasters { disaster-id: disaster-id })
)

;; Get task details
(define-read-only (get-task (task-id uint))
  (map-get? relief-tasks { task-id: task-id })
)

;; Get volunteer profile
(define-read-only (get-volunteer (volunteer principal))
  (map-get? volunteers { volunteer-id: volunteer })
)

;; Get task assignment
(define-read-only (get-task-assignment (task-id uint) (volunteer principal))
  (map-get? task-assignments { task-id: task-id, volunteer: volunteer })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-disasters: (var-get total-disasters),
    total-volunteers: (var-get total-volunteers),
    total-donations: (var-get total-donations),
    total-tasks-completed: (var-get total-tasks-completed),
    total-people-helped: (var-get total-people-helped),
    contract-balance: (var-get contract-balance),
    emergency-fund: (var-get emergency-fund)
  }
)

;; Check if user is authorized coordinator
(define-read-only (is-authorized-coordinator (user principal))
  (is-some (map-get? coordinator-certifications { coordinator: user }))
)

;; Get active disasters (simplified - returns recent ones)
(define-read-only (get-recent-disaster (offset uint))
  (let ((target-id (- (var-get next-disaster-id) offset)))
    (if (> target-id u0)
      (map-get? disasters { disaster-id: target-id })
      none
    )
  )
)

;; Get open tasks for disaster
(define-read-only (get-recent-task (offset uint))
  (let ((target-id (- (var-get next-task-id) offset)))
    (if (> target-id u0)
      (map-get? relief-tasks { task-id: target-id })
      none
    )
  )
)

;; Owner-only administrative functions

;; Certify coordinator
(define-public (certify-coordinator 
  (coordinator principal)
  (certification-level uint)
  (specializations (string-ascii 256))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= certification-level u1) (<= certification-level u5)) err-invalid-verification)
    
    (map-set coordinator-certifications
      { coordinator: coordinator }
      {
        certification-level: certification-level,
        specializations: specializations,
        disasters-managed: u0,
        success-rate: u0,
        last-certification-block: stacks-block-height,
        certification-authority: tx-sender
      }
    )
    
    (ok true)
  )
)

;; Verify disaster (official validation)
(define-public (verify-disaster (disaster-id uint))
  (let (
    (disaster-data (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-disaster-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set disasters
      { disaster-id: disaster-id }
      (merge disaster-data { verified: true })
    )
    
    (ok true)
  )
)

;; Emergency fund allocation
(define-public (allocate-emergency-funds (disaster-id uint) (amount uint))
  (let (
    (disaster-data (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-disaster-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get emergency-fund)) err-insufficient-funds)
    (asserts! (get verified disaster-data) err-invalid-disaster)
    
    (var-set emergency-fund (- (var-get emergency-fund) amount))
    (map-set disasters
      { disaster-id: disaster-id }
      (merge disaster-data {
        total-funding: (+ (get total-funding disaster-data) amount)
      })
    )
    
    (ok amount)
  )
)

;; Fund emergency reserve
(define-public (fund-emergency-reserve (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set emergency-fund (+ (var-get emergency-fund) amount))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok amount)
  )
)

;; Close disaster
(define-public (close-disaster (disaster-id uint))
  (let (
    (disaster-data (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-disaster-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get coordinator disaster-data))) err-not-authorized)
    
    (map-set disasters
      { disaster-id: disaster-id }
      (merge disaster-data { status: "closed" })
    )
    
    (ok true)
  )
)