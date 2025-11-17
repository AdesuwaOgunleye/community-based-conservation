;; Community Conservation Coordinator
;; Manages biodiversity protection, habitat restoration, volunteer stewardship, and environmental monitoring

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-inactive (err u105))

(define-data-var platform-active bool true)
(define-data-var total-projects uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var total-habitats uint u0)
(define-data-var biodiversity-score uint u500)

(define-map conservation-projects uint {
    project-name: (string-ascii 150),
    coordinator: principal,
    location: (string-ascii 100),
    project-type: (string-ascii 50),
    target-species: (string-ascii 200),
    status: (string-ascii 20),
    start-date: uint,
    volunteers-needed: uint,
    volunteers-assigned: uint
})

(define-map volunteers principal {
    name: (string-ascii 100),
    skills: (string-ascii 200),
    active: bool,
    projects-joined: uint,
    hours-contributed: uint,
    registered-at: uint
})

(define-map habitat-restoration uint {
    habitat-name: (string-ascii 150),
    ecosystem-type: (string-ascii 50),
    area-size: uint,
    restoration-stage: (string-ascii 30),
    coordinator: principal,
    biodiversity-increase: uint,
    started-at: uint
})

(define-map biodiversity-monitoring uint {
    species-name: (string-ascii 100),
    population-count: uint,
    habitat-id: uint,
    health-status: (string-ascii 30),
    recorded-by: principal,
    recorded-at: uint
})

(define-map education-programs uint {
    program-name: (string-ascii 150),
    instructor: principal,
    max-participants: uint,
    enrolled: uint,
    scheduled-date: uint,
    completed: bool
})

(define-map resource-inventory uint {
    resource-type: (string-ascii 100),
    quantity: uint,
    allocated-to-project: uint,
    status: (string-ascii 20)
})

(define-map impact-metrics uint {
    metric-name: (string-ascii 100),
    value: uint,
    project-id: uint,
    measured-at: uint
})

(define-read-only (get-conservation-project (project-id uint))
    (ok (map-get? conservation-projects project-id))
)

(define-read-only (get-volunteer (volunteer principal))
    (ok (map-get? volunteers volunteer))
)

(define-read-only (get-habitat (habitat-id uint))
    (ok (map-get? habitat-restoration habitat-id))
)

(define-read-only (get-biodiversity-data (monitoring-id uint))
    (ok (map-get? biodiversity-monitoring monitoring-id))
)

(define-read-only (get-education-program (program-id uint))
    (ok (map-get? education-programs program-id))
)

(define-read-only (get-platform-stats)
    (ok {
        active: (var-get platform-active),
        total-projects: (var-get total-projects),
        total-volunteers: (var-get total-volunteers),
        total-habitats: (var-get total-habitats),
        biodiversity-score: (var-get biodiversity-score)
    })
)

(define-public (register-volunteer (name (string-ascii 100)) (skills (string-ascii 200)))
    (begin
        (asserts! (var-get platform-active) err-inactive)
        (asserts! (is-none (map-get? volunteers tx-sender)) err-already-exists)
        (map-set volunteers tx-sender {
            name: name,
            skills: skills,
            active: true,
            projects-joined: u0,
            hours-contributed: u0,
            registered-at: stacks-block-height
        })
        (var-set total-volunteers (+ (var-get total-volunteers) u1))
        (ok true)
    )
)

(define-public (create-conservation-project (project-name (string-ascii 150)) (location (string-ascii 100)) (project-type (string-ascii 50)) (target-species (string-ascii 200)) (volunteers-needed uint))
    (let ((project-id (+ (var-get total-projects) u1)))
        (asserts! (var-get platform-active) err-inactive)
        (asserts! (> volunteers-needed u0) err-invalid-input)
        (map-set conservation-projects project-id {
            project-name: project-name,
            coordinator: tx-sender,
            location: location,
            project-type: project-type,
            target-species: target-species,
            status: "active",
            start-date: stacks-block-height,
            volunteers-needed: volunteers-needed,
            volunteers-assigned: u0
        })
        (var-set total-projects project-id)
        (ok project-id)
    )
)

(define-public (join-conservation-project (project-id uint))
    (let (
        (project (unwrap! (map-get? conservation-projects project-id) err-not-found))
        (volunteer-data (unwrap! (map-get? volunteers tx-sender) err-not-found))
    )
        (asserts! (get active volunteer-data) err-unauthorized)
        (asserts! (< (get volunteers-assigned project) (get volunteers-needed project)) err-invalid-input)
        (map-set conservation-projects project-id
            (merge project { volunteers-assigned: (+ (get volunteers-assigned project) u1) })
        )
        (map-set volunteers tx-sender
            (merge volunteer-data { projects-joined: (+ (get projects-joined volunteer-data) u1) })
        )
        (ok true)
    )
)

(define-public (create-habitat-restoration (habitat-name (string-ascii 150)) (ecosystem-type (string-ascii 50)) (area-size uint))
    (let ((habitat-id (+ (var-get total-habitats) u1)))
        (asserts! (var-get platform-active) err-inactive)
        (asserts! (> area-size u0) err-invalid-input)
        (map-set habitat-restoration habitat-id {
            habitat-name: habitat-name,
            ecosystem-type: ecosystem-type,
            area-size: area-size,
            restoration-stage: "planning",
            coordinator: tx-sender,
            biodiversity-increase: u0,
            started-at: stacks-block-height
        })
        (var-set total-habitats habitat-id)
        (ok habitat-id)
    )
)

(define-public (update-habitat-status (habitat-id uint) (restoration-stage (string-ascii 30)) (biodiversity-increase uint))
    (let ((habitat (unwrap! (map-get? habitat-restoration habitat-id) err-not-found)))
        (asserts! (is-eq tx-sender (get coordinator habitat)) err-unauthorized)
        (map-set habitat-restoration habitat-id
            (merge habitat {
                restoration-stage: restoration-stage,
                biodiversity-increase: biodiversity-increase
            })
        )
        (ok true)
    )
)

(define-public (record-biodiversity (species-name (string-ascii 100)) (population-count uint) (habitat-id uint) (health-status (string-ascii 30)))
    (let (
        (monitoring-id (+ (var-get total-projects) u1))
        (volunteer-data (unwrap! (map-get? volunteers tx-sender) err-not-found))
    )
        (asserts! (get active volunteer-data) err-unauthorized)
        (map-set biodiversity-monitoring monitoring-id {
            species-name: species-name,
            population-count: population-count,
            habitat-id: habitat-id,
            health-status: health-status,
            recorded-by: tx-sender,
            recorded-at: stacks-block-height
        })
        (ok monitoring-id)
    )
)

(define-public (schedule-education-program (program-name (string-ascii 150)) (max-participants uint) (scheduled-date uint))
    (let (
        (program-id (+ (var-get total-projects) u1))
        (volunteer-data (unwrap! (map-get? volunteers tx-sender) err-not-found))
    )
        (asserts! (get active volunteer-data) err-unauthorized)
        (asserts! (> max-participants u0) err-invalid-input)
        (map-set education-programs program-id {
            program-name: program-name,
            instructor: tx-sender,
            max-participants: max-participants,
            enrolled: u0,
            scheduled-date: scheduled-date,
            completed: false
        })
        (ok program-id)
    )
)

(define-public (enroll-education-program (program-id uint))
    (let ((program (unwrap! (map-get? education-programs program-id) err-not-found)))
        (asserts! (not (get completed program)) err-invalid-input)
        (asserts! (< (get enrolled program) (get max-participants program)) err-invalid-input)
        (map-set education-programs program-id
            (merge program { enrolled: (+ (get enrolled program) u1) })
        )
        (ok true)
    )
)

(define-public (add-resource (resource-type (string-ascii 100)) (quantity uint))
    (let ((resource-id (+ (var-get total-projects) u1)))
        (asserts! (var-get platform-active) err-inactive)
        (asserts! (> quantity u0) err-invalid-input)
        (map-set resource-inventory resource-id {
            resource-type: resource-type,
            quantity: quantity,
            allocated-to-project: u0,
            status: "available"
        })
        (ok resource-id)
    )
)

(define-public (record-impact-metric (metric-name (string-ascii 100)) (value uint) (project-id uint))
    (let ((metric-id (+ (var-get total-projects) u1)))
        (asserts! (var-get platform-active) err-inactive)
        (map-set impact-metrics metric-id {
            metric-name: metric-name,
            value: value,
            project-id: project-id,
            measured-at: stacks-block-height
        })
        (ok metric-id)
    )
)

(define-public (toggle-platform)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set platform-active (not (var-get platform-active)))
        (ok (var-get platform-active))
    )
)

(define-public (update-biodiversity-score (new-score uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-score u1000) err-invalid-input)
        (var-set biodiversity-score new-score)
        (ok true)
    )
)

