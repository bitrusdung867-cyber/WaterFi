;; borehole-registry
;; Water Infrastructure Project Registry for Clean Water Access Tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-status (err u203))
(define-constant err-project-exists (err u204))
(define-constant err-invalid-milestone (err u205))
(define-constant err-insufficient-capacity (err u206))
(define-constant err-invalid-coordinates (err u207))

;; Project status constants
(define-constant status-planning "planning")
(define-constant status-approved "approved")
(define-constant status-construction "construction")
(define-constant status-operational "operational")
(define-constant status-maintenance "maintenance")
(define-constant status-inactive "inactive")

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var total-projects uint u0)
(define-data-var operational-projects uint u0)
(define-data-var total-water-capacity uint u0)
(define-data-var total-registered-contractors uint u0)

;; Data Maps
(define-map water-projects
  { project-id: uint }
  {
    project-name: (string-ascii 100),
    project-type: (string-ascii 50), ;; borehole, well, pump-system, treatment-plant
    project-owner: principal,
    contractor: principal,
    location-country: (string-ascii 50),
    location-region: (string-ascii 100),
    latitude: int,
    longitude: int,
    estimated-capacity: uint, ;; liters per day
    actual-capacity: uint,
    population-served: uint,
    project-status: (string-ascii 20),
    is-underserved-area: bool,
    is-sustainable: bool,
    created-at: uint,
    approved-at: (optional uint),
    completed-at: (optional uint),
    last-maintenance: (optional uint)
  }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    milestone-name: (string-ascii 100),
    description: (string-ascii 300),
    target-date: uint,
    completion-date: (optional uint),
    verification-required: bool,
    verified-by: (optional principal),
    milestone-status: (string-ascii 20)
  }
)

(define-map registered-contractors
  { contractor: principal }
  {
    organization-name: (string-ascii 100),
    verification-date: uint,
    projects-completed: uint,
    total-capacity-delivered: uint,
    certification-level: (string-ascii 20),
    is-active: bool
  }
)

(define-map project-verifications
  { project-id: uint, verification-type: (string-ascii 50) }
  {
    verifier: principal,
    verification-date: uint,
    verification-notes: (string-ascii 300),
    photos-hash: (string-ascii 64),
    water-quality-results: (optional (string-ascii 100)),
    community-feedback: (string-ascii 200)
  }
)

(define-map community-reports
  { project-id: uint, report-id: uint }
  {
    reporter: principal,
    report-type: (string-ascii 30), ;; maintenance-needed, quality-issue, access-problem
    description: (string-ascii 300),
    urgency-level: uint, ;; 1-5 scale
    reported-at: uint,
    addressed: bool,
    response-notes: (string-ascii 200)
  }
)

(define-map regional-statistics
  { region: (string-ascii 100) }
  {
    total-projects: uint,
    operational-projects: uint,
    total-capacity: uint,
    population-served: uint,
    average-capacity: uint
  }
)

;; Contractor Management
(define-public (register-contractor 
    (contractor principal)
    (organization-name (string-ascii 100))
    (certification-level (string-ascii 20))
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set registered-contractors
      { contractor: contractor }
      {
        organization-name: organization-name,
        verification-date: stacks-block-height,
        projects-completed: u0,
        total-capacity-delivered: u0,
        certification-level: certification-level,
        is-active: true
      }
    )
    (var-set total-registered-contractors (+ (var-get total-registered-contractors) u1))
    (print { event: "contractor-registered", contractor: contractor, organization: organization-name })
    (ok true)
  )
)

(define-public (update-contractor-status (contractor principal) (is-active bool))
  (let ((contractor-info (unwrap! (map-get? registered-contractors { contractor: contractor }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (map-set registered-contractors
        { contractor: contractor }
        (merge contractor-info { is-active: is-active })
      )
      (print { event: "contractor-status-updated", contractor: contractor, active: is-active })
      (ok true)
    )
  )
)

;; Project Registration
(define-public (register-project
    (project-name (string-ascii 100))
    (project-type (string-ascii 50))
    (contractor principal)
    (location-country (string-ascii 50))
    (location-region (string-ascii 100))
    (latitude int)
    (longitude int)
    (estimated-capacity uint)
    (population-served uint)
    (is-underserved-area bool)
    (is-sustainable bool)
  )
  (let (
    (project-id (var-get next-project-id))
    (contractor-info (unwrap! (map-get? registered-contractors { contractor: contractor }) err-unauthorized))
  )
    (begin
      (asserts! (get is-active contractor-info) err-unauthorized)
      (asserts! (> estimated-capacity u0) err-insufficient-capacity)
      (asserts! (and (>= latitude -90000000) (<= latitude 90000000)) err-invalid-coordinates)
      (asserts! (and (>= longitude -180000000) (<= longitude 180000000)) err-invalid-coordinates)
      
      (map-set water-projects
        { project-id: project-id }
        {
          project-name: project-name,
          project-type: project-type,
          project-owner: tx-sender,
          contractor: contractor,
          location-country: location-country,
          location-region: location-region,
          latitude: latitude,
          longitude: longitude,
          estimated-capacity: estimated-capacity,
          actual-capacity: u0,
          population-served: population-served,
          project-status: status-planning,
          is-underserved-area: is-underserved-area,
          is-sustainable: is-sustainable,
          created-at: stacks-block-height,
          approved-at: none,
          completed-at: none,
          last-maintenance: none
        }
      )
      
      ;; Update counters
      (var-set next-project-id (+ project-id u1))
      (var-set total-projects (+ (var-get total-projects) u1))
      
      ;; Initialize milestones
      (create-default-milestones project-id)
      
      (print { 
        event: "project-registered", 
        project-id: project-id, 
        name: project-name, 
        contractor: contractor,
        capacity: estimated-capacity
      })
      (ok project-id)
    )
  )
)

;; Project Status Management
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let ((project (unwrap! (map-get? water-projects { project-id: project-id }) err-not-found)))
    (begin
      (asserts! (or (is-eq tx-sender contract-owner) 
                   (is-eq tx-sender (get project-owner project))
                   (is-eq tx-sender (get contractor project))) err-unauthorized)
      
      ;; Update operational projects counter
      (if (and (is-eq new-status status-operational) (not (is-eq (get project-status project) status-operational)))
        (begin
          (var-set operational-projects (+ (var-get operational-projects) u1))
          (var-set total-water-capacity (+ (var-get total-water-capacity) (get actual-capacity project)))
        )
        (if (and (not (is-eq new-status status-operational)) (is-eq (get project-status project) status-operational))
          (begin
            (var-set operational-projects (- (var-get operational-projects) u1))
            (var-set total-water-capacity (- (var-get total-water-capacity) (get actual-capacity project)))
          )
          false
        )
      )
      
      (map-set water-projects
        { project-id: project-id }
        (merge project { 
          project-status: new-status,
          approved-at: (if (is-eq new-status status-approved) (some stacks-block-height) (get approved-at project)),
          completed-at: (if (is-eq new-status status-operational) (some stacks-block-height) (get completed-at project))
        })
      )
      
      ;; Update contractor statistics
      (if (is-eq new-status status-operational)
        (update-contractor-statistics (get contractor project) (get actual-capacity project))
        false
      )
      
      ;; Update regional statistics
      (update-regional-stats (get location-region project) project-id new-status)
      
      (print { event: "project-status-updated", project-id: project-id, status: new-status })
      (ok true)
    )
  )
)

(define-public (update-project-capacity (project-id uint) (actual-capacity uint))
  (let ((project (unwrap! (map-get? water-projects { project-id: project-id }) err-not-found)))
    (begin
      (asserts! (or (is-eq tx-sender (get contractor project)) (is-eq tx-sender contract-owner)) err-unauthorized)
      (asserts! (> actual-capacity u0) err-insufficient-capacity)
      
      (map-set water-projects
        { project-id: project-id }
        (merge project { actual-capacity: actual-capacity })
      )
      
      ;; Update total capacity if project is operational
      (if (is-eq (get project-status project) status-operational)
        (var-set total-water-capacity (+ (- (var-get total-water-capacity) (get actual-capacity project)) actual-capacity))
        false
      )
      
      (print { event: "project-capacity-updated", project-id: project-id, capacity: actual-capacity })
      (ok true)
    )
  )
)

;; Milestone Management
(define-public (update-milestone-status 
    (project-id uint)
    (milestone-id uint)
    (new-status (string-ascii 20))
    (completion-notes (string-ascii 200))
  )
  (let (
    (project (unwrap! (map-get? water-projects { project-id: project-id }) err-not-found))
    (milestone (unwrap! (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id }) err-invalid-milestone))
  )
    (begin
      (asserts! (or (is-eq tx-sender (get contractor project)) (is-eq tx-sender contract-owner)) err-unauthorized)
      
      (map-set project-milestones
        { project-id: project-id, milestone-id: milestone-id }
        (merge milestone { 
          milestone-status: new-status,
          completion-date: (if (is-eq new-status "completed") (some stacks-block-height) none),
          verified-by: (if (is-eq new-status "verified") (some tx-sender) none)
        })
      )
      
      (print { event: "milestone-updated", project-id: project-id, milestone-id: milestone-id, status: new-status })
      (ok true)
    )
  )
)

;; Verification Functions
(define-public (submit-project-verification 
    (project-id uint)
    (verification-type (string-ascii 50))
    (verification-notes (string-ascii 300))
    (photos-hash (string-ascii 64))
    (water-quality-results (optional (string-ascii 100)))
    (community-feedback (string-ascii 200))
  )
  (let ((project (unwrap! (map-get? water-projects { project-id: project-id }) err-not-found)))
    (begin
      (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get contractor project))) err-unauthorized)
      
      (map-set project-verifications
        { project-id: project-id, verification-type: verification-type }
        {
          verifier: tx-sender,
          verification-date: stacks-block-height,
          verification-notes: verification-notes,
          photos-hash: photos-hash,
          water-quality-results: water-quality-results,
          community-feedback: community-feedback
        }
      )
      
      (print { event: "verification-submitted", project-id: project-id, type: verification-type, verifier: tx-sender })
      (ok true)
    )
  )
)

;; Community Reporting
(define-public (submit-community-report 
    (project-id uint)
    (report-id uint)
    (report-type (string-ascii 30))
    (description (string-ascii 300))
    (urgency-level uint)
  )
  (begin
    (asserts! (is-some (map-get? water-projects { project-id: project-id })) err-not-found)
    (asserts! (<= urgency-level u5) err-invalid-status)
    (asserts! (> urgency-level u0) err-invalid-status)
    
    (map-set community-reports
      { project-id: project-id, report-id: report-id }
      {
        reporter: tx-sender,
        report-type: report-type,
        description: description,
        urgency-level: urgency-level,
        reported-at: stacks-block-height,
        addressed: false,
        response-notes: ""
      }
    )
    
    (print { event: "community-report-submitted", project-id: project-id, report-id: report-id, urgency: urgency-level })
    (ok true)
  )
)

;; Helper Functions
(define-private (create-default-milestones (project-id uint))
  (begin
    (map-set project-milestones
      { project-id: project-id, milestone-id: u1 }
      {
        milestone-name: "Site Assessment",
        description: "Complete site survey and feasibility study",
        target-date: (+ stacks-block-height u1440), ;; ~10 days
        completion-date: none,
        verification-required: true,
        verified-by: none,
        milestone-status: "pending"
      }
    )
    (map-set project-milestones
      { project-id: project-id, milestone-id: u2 }
      {
        milestone-name: "Construction Start",
        description: "Begin borehole drilling or construction",
        target-date: (+ stacks-block-height u4320), ;; ~30 days
        completion-date: none,
        verification-required: true,
        verified-by: none,
        milestone-status: "pending"
      }
    )
    (map-set project-milestones
      { project-id: project-id, milestone-id: u3 }
      {
        milestone-name: "Water Testing",
        description: "Complete water quality testing and certification",
        target-date: (+ stacks-block-height u8640), ;; ~60 days
        completion-date: none,
        verification-required: true,
        verified-by: none,
        milestone-status: "pending"
      }
    )
    (map-set project-milestones
      { project-id: project-id, milestone-id: u4 }
      {
        milestone-name: "Community Handover",
        description: "Project completion and community training",
        target-date: (+ stacks-block-height u12960), ;; ~90 days
        completion-date: none,
        verification-required: true,
        verified-by: none,
        milestone-status: "pending"
      }
    )
  )
)

(define-private (update-contractor-statistics (contractor principal) (capacity uint))
  (let ((contractor-data (unwrap-panic (map-get? registered-contractors { contractor: contractor }))))
    (map-set registered-contractors
      { contractor: contractor }
      (merge contractor-data {
        projects-completed: (+ (get projects-completed contractor-data) u1),
        total-capacity-delivered: (+ (get total-capacity-delivered contractor-data) capacity)
      })
    )
  )
)

(define-private (update-regional-stats (region (string-ascii 100)) (project-id uint) (status (string-ascii 20)))
  (let ((current-stats (default-to 
                        { total-projects: u0, operational-projects: u0, total-capacity: u0, population-served: u0, average-capacity: u0 }
                        (map-get? regional-statistics { region: region })))
        (project (unwrap-panic (map-get? water-projects { project-id: project-id }))))
    (map-set regional-statistics
      { region: region }
      {
        total-projects: (+ (get total-projects current-stats) u1),
        operational-projects: (if (is-eq status status-operational) 
                               (+ (get operational-projects current-stats) u1)
                               (get operational-projects current-stats)),
        total-capacity: (if (is-eq status status-operational)
                         (+ (get total-capacity current-stats) (get actual-capacity project))
                         (get total-capacity current-stats)),
        population-served: (if (is-eq status status-operational)
                            (+ (get population-served current-stats) (get population-served project))
                            (get population-served current-stats)),
        average-capacity: u0 ;; Will be calculated in read-only function
      }
    )
  )
)

;; Read-only Functions
(define-read-only (get-project (project-id uint))
  (map-get? water-projects { project-id: project-id })
)

(define-read-only (get-project-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-contractor-info (contractor principal))
  (map-get? registered-contractors { contractor: contractor })
)

(define-read-only (get-project-verification (project-id uint) (verification-type (string-ascii 50)))
  (map-get? project-verifications { project-id: project-id, verification-type: verification-type })
)

(define-read-only (get-community-report (project-id uint) (report-id uint))
  (map-get? community-reports { project-id: project-id, report-id: report-id })
)

(define-read-only (get-regional-statistics (region (string-ascii 100)))
  (map-get? regional-statistics { region: region })
)

(define-read-only (get-platform-statistics)
  {
    total-projects: (var-get total-projects),
    operational-projects: (var-get operational-projects),
    total-water-capacity: (var-get total-water-capacity),
    verified-contractors: (var-get total-registered-contractors),
    next-project-id: (var-get next-project-id)
  }
)

(define-read-only (get-project-count)
  (var-get total-projects)
)

(define-read-only (get-operational-project-count)
  (var-get operational-projects)
)

(define-read-only (get-total-water-capacity)
  (var-get total-water-capacity)
)

