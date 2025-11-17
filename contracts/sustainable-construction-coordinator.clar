;; Sustainable Construction Coordinator
;; Manages sustainable construction contractor certification and project coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-not-certified (err u105))
(define-constant err-insufficient-funds (err u106))

;; Data Variables
(define-data-var contractor-nonce uint u0)
(define-data-var project-nonce uint u0)
(define-data-var material-nonce uint u0)
(define-data-var min-certification-score uint u70)

;; Data Maps
(define-map contractors
    principal
    {
        name: (string-ascii 100),
        certification-level: (string-ascii 20),
        certification-score: uint,
        certified-at: uint,
        projects-completed: uint,
        total-waste-reduction: uint,
        active: bool,
        specializations: (string-ascii 200)
    }
)

(define-map construction-projects
    uint
    {
        contractor: principal,
        client: principal,
        title: (string-ascii 200),
        project-type: (string-ascii 50),
        status: (string-ascii 20),
        budget: uint,
        started-at: uint,
        completed-at: (optional uint),
        waste-generated: uint,
        waste-recycled: uint,
        sustainability-score: uint
    }
)

(define-map green-materials
    uint
    {
        material-name: (string-ascii 100),
        supplier: principal,
        eco-rating: uint,
        carbon-footprint: uint,
        verified: bool,
        added-at: uint
    }
)

(define-map project-materials
    {project-id: uint, material-id: uint}
    {
        quantity: uint,
        cost: uint,
        added-at: uint
    }
)

(define-map certification-records
    {contractor: principal, course-id: uint}
    {
        completed-at: uint,
        score: uint,
        certification-type: (string-ascii 50)
    }
)

(define-map waste-tracking
    {project-id: uint}
    {
        total-waste: uint,
        recycled-waste: uint,
        landfill-waste: uint,
        last-updated: uint
    }
)

(define-map project-assessments
    {project-id: uint}
    {
        assessor: principal,
        score: uint,
        certified: bool,
        assessed-at: uint,
        notes-hash: (string-ascii 64)
    }
)

;; Read-only functions
(define-read-only (get-contractor (contractor-address principal))
    (map-get? contractors contractor-address)
)

(define-read-only (get-project (project-id uint))
    (map-get? construction-projects project-id)
)

(define-read-only (get-material (material-id uint))
    (map-get? green-materials material-id)
)

(define-read-only (get-project-material (project-id uint) (material-id uint))
    (map-get? project-materials {project-id: project-id, material-id: material-id})
)

(define-read-only (get-certification (contractor principal) (course-id uint))
    (map-get? certification-records {contractor: contractor, course-id: course-id})
)

(define-read-only (get-waste-stats (project-id uint))
    (map-get? waste-tracking {project-id: project-id})
)

(define-read-only (get-assessment (project-id uint))
    (map-get? project-assessments {project-id: project-id})
)

(define-read-only (get-contractor-nonce)
    (ok (var-get contractor-nonce))
)

(define-read-only (get-project-nonce)
    (ok (var-get project-nonce))
)

(define-read-only (get-material-nonce)
    (ok (var-get material-nonce))
)

(define-read-only (is-certified-contractor (contractor principal))
    (match (map-get? contractors contractor)
        cont-data (and (get active cont-data) (>= (get certification-score cont-data) (var-get min-certification-score)))
        false
    )
)

;; Public functions

;; Register as contractor
(define-public (register-contractor (name (string-ascii 100)) (specializations (string-ascii 200)))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? contractors caller)) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-input)
        
        (map-set contractors caller {
            name: name,
            certification-level: "pending",
            certification-score: u0,
            certified-at: u0,
            projects-completed: u0,
            total-waste-reduction: u0,
            active: false,
            specializations: specializations
        })
        (var-set contractor-nonce (+ (var-get contractor-nonce) u1))
        (ok true)
    )
)

;; Complete certification course
(define-public (complete-certification (course-id uint) (score uint) (certification-type (string-ascii 50)))
    (let
        (
            (caller tx-sender)
            (cont-data (unwrap! (map-get? contractors caller) err-not-found))
        )
        (asserts! (<= score u100) err-invalid-input)
        (asserts! (> (len certification-type) u0) err-invalid-input)
        
        (map-set certification-records
            {contractor: caller, course-id: course-id}
            {
                completed-at: stacks-block-height,
                score: score,
                certification-type: certification-type
            }
        )
        
        (let
            ((new-score (+ (get certification-score cont-data) score)))
            (map-set contractors caller
                (merge cont-data {
                    certification-score: new-score,
                    active: (>= new-score (var-get min-certification-score)),
                    certification-level: (if (>= new-score u90) "gold" (if (>= new-score (var-get min-certification-score)) "certified" "pending")),
                    certified-at: (if (>= new-score (var-get min-certification-score)) stacks-block-height (get certified-at cont-data))
                })
            )
        )
        (ok true)
    )
)

;; Create construction project
(define-public (create-project
    (client principal)
    (title (string-ascii 200))
    (project-type (string-ascii 50))
    (budget uint))
    (let
        (
            (caller tx-sender)
            (cont-data (unwrap! (map-get? contractors caller) err-not-certified))
            (project-id (var-get project-nonce))
        )
        (asserts! (get active cont-data) err-not-certified)
        (asserts! (> (len title) u0) err-invalid-input)
        (asserts! (> budget u0) err-invalid-input)
        
        (map-set construction-projects project-id {
            contractor: caller,
            client: client,
            title: title,
            project-type: project-type,
            status: "planning",
            budget: budget,
            started-at: stacks-block-height,
            completed-at: none,
            waste-generated: u0,
            waste-recycled: u0,
            sustainability-score: u0
        })
        
        (map-set waste-tracking
            {project-id: project-id}
            {
                total-waste: u0,
                recycled-waste: u0,
                landfill-waste: u0,
                last-updated: stacks-block-height
            }
        )
        
        (var-set project-nonce (+ project-id u1))
        (ok project-id)
    )
)

;; Add green material
(define-public (add-green-material
    (material-name (string-ascii 100))
    (eco-rating uint)
    (carbon-footprint uint))
    (let
        (
            (caller tx-sender)
            (material-id (var-get material-nonce))
        )
        (asserts! (> (len material-name) u0) err-invalid-input)
        (asserts! (<= eco-rating u100) err-invalid-input)
        
        (map-set green-materials material-id {
            material-name: material-name,
            supplier: caller,
            eco-rating: eco-rating,
            carbon-footprint: carbon-footprint,
            verified: false,
            added-at: stacks-block-height
        })
        
        (var-set material-nonce (+ material-id u1))
        (ok material-id)
    )
)

;; Verify green material (owner only)
(define-public (verify-material (material-id uint))
    (let
        (
            (material (unwrap! (map-get? green-materials material-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set green-materials material-id
            (merge material {verified: true})
        )
        (ok true)
    )
)

;; Add material to project
(define-public (add-material-to-project (project-id uint) (material-id uint) (quantity uint) (cost uint))
    (let
        (
            (caller tx-sender)
            (project (unwrap! (map-get? construction-projects project-id) err-not-found))
            (material (unwrap! (map-get? green-materials material-id) err-not-found))
        )
        (asserts! (is-eq caller (get contractor project)) err-unauthorized)
        (asserts! (get verified material) err-not-certified)
        (asserts! (> quantity u0) err-invalid-input)
        
        (map-set project-materials
            {project-id: project-id, material-id: material-id}
            {
                quantity: quantity,
                cost: cost,
                added-at: stacks-block-height
            }
        )
        (ok true)
    )
)

;; Update waste tracking
(define-public (update-waste-tracking (project-id uint) (total uint) (recycled uint))
    (let
        (
            (caller tx-sender)
            (project (unwrap! (map-get? construction-projects project-id) err-not-found))
            (waste-data (unwrap! (map-get? waste-tracking {project-id: project-id}) err-not-found))
        )
        (asserts! (is-eq caller (get contractor project)) err-unauthorized)
        (asserts! (<= recycled total) err-invalid-input)
        
        (map-set waste-tracking
            {project-id: project-id}
            (merge waste-data {
                total-waste: total,
                recycled-waste: recycled,
                landfill-waste: (- total recycled),
                last-updated: stacks-block-height
            })
        )
        
        (map-set construction-projects project-id
            (merge project {
                waste-generated: total,
                waste-recycled: recycled
            })
        )
        (ok true)
    )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
    (let
        (
            (caller tx-sender)
            (project (unwrap! (map-get? construction-projects project-id) err-not-found))
            (cont-data (unwrap! (map-get? contractors caller) err-not-found))
        )
        (asserts! (is-eq caller (get contractor project)) err-unauthorized)
        (asserts! (> (len new-status) u0) err-invalid-input)
        
        (map-set construction-projects project-id
            (merge project {
                status: new-status,
                completed-at: (if (is-eq new-status "completed") (some stacks-block-height) none)
            })
        )
        
        (if (is-eq new-status "completed")
            (map-set contractors caller
                (merge cont-data {projects-completed: (+ (get projects-completed cont-data) u1)})
            )
            true
        )
        (ok true)
    )
)

;; Assess project sustainability
(define-public (assess-project (project-id uint) (score uint) (notes-hash (string-ascii 64)))
    (let
        (
            (caller tx-sender)
            (project (unwrap! (map-get? construction-projects project-id) err-not-found))
        )
        (asserts! (<= score u100) err-invalid-input)
        (asserts! (> (len notes-hash) u0) err-invalid-input)
        
        (map-set project-assessments
            {project-id: project-id}
            {
                assessor: caller,
                score: score,
                certified: (>= score u75),
                assessed-at: stacks-block-height,
                notes-hash: notes-hash
            }
        )
        
        (map-set construction-projects project-id
            (merge project {sustainability-score: score})
        )
        (ok true)
    )
)

;; Update certification threshold (owner only)
(define-public (update-certification-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-threshold u100) err-invalid-input)
        (var-set min-certification-score new-threshold)
        (ok true)
    )
)

