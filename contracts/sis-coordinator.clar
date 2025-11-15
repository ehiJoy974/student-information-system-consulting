(define-map system-selections
  { selection-id: uint }
  {
    institution-name: (string-ascii 256),
    system-name: (string-ascii 256),
    implementation-stage: (string-ascii 100),
    go-live-date: uint,
    status: (string-ascii 50)
  }
)

(define-map data-migration-tasks
  { migration-id: uint }
  {
    task-name: (string-ascii 256),
    source-system: (string-ascii 100),
    target-system: (string-ascii 100),
    records-count: uint,
    completion-percentage: uint,
    status: (string-ascii 50)
  }
)

(define-map training-programs
  { program-id: uint }
  {
    program-name: (string-ascii 256),
    staff-count: uint,
    modules-count: uint,
    completion-percentage: uint,
    status: (string-ascii 50)
  }
)

(define-map optimization-initiatives
  { initiative-id: uint }
  {
    initiative-name: (string-ascii 256),
    description: (string-ascii 500),
    priority-level: uint,
    expected-impact: (string-ascii 200),
    status: (string-ascii 50)
  }
)

(define-data-var total-selections uint u0)
(define-data-var total-migrations uint u0)
(define-data-var total-trainings uint u0)
(define-data-var total-initiatives uint u0)
(define-data-var coordinator-principal principal tx-sender)

(define-public (create-system-selection (institution (string-ascii 256)) (system-name (string-ascii 256)) (stage (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (let ((selection-id (var-get total-selections)))
      (map-set system-selections
        { selection-id: selection-id }
        {
          institution-name: institution,
          system-name: system-name,
          implementation-stage: stage,
          go-live-date: u0,
          status: "planning"
        }
      )
      (var-set total-selections (+ (var-get total-selections) u1))
      (ok selection-id)
    )
  )
)

(define-public (update-implementation-stage (selection-id uint) (new-stage (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (match (map-get? system-selections { selection-id: selection-id })
      selection
        (begin
          (map-set system-selections
            { selection-id: selection-id }
            (merge selection { implementation-stage: new-stage })
          )
          (ok true)
        )
      (err u101)
    )
  )
)

(define-public (set-go-live-date (selection-id uint) (go-live-date uint))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (match (map-get? system-selections { selection-id: selection-id })
      selection
        (begin
          (map-set system-selections
            { selection-id: selection-id }
            (merge selection { go-live-date: go-live-date })
          )
          (ok true)
        )
      (err u101)
    )
  )
)

(define-public (create-migration-task (task-name (string-ascii 256)) (source (string-ascii 100)) (target (string-ascii 100)) (record-count uint))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (let ((migration-id (var-get total-migrations)))
      (map-set data-migration-tasks
        { migration-id: migration-id }
        {
          task-name: task-name,
          source-system: source,
          target-system: target,
          records-count: record-count,
          completion-percentage: u0,
          status: "pending"
        }
      )
      (var-set total-migrations (+ (var-get total-migrations) u1))
      (ok migration-id)
    )
  )
)

(define-public (update-migration-progress (migration-id uint) (completion-pct uint))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (asserts! (<= completion-pct u100) (err u102))
    (match (map-get? data-migration-tasks { migration-id: migration-id })
      task
        (begin
          (map-set data-migration-tasks
            { migration-id: migration-id }
            (merge task
              {
                completion-percentage: completion-pct,
                status: (if (is-eq completion-pct u100) "completed" "in-progress")
              }
            )
          )
          (ok true)
        )
      (err u103)
    )
  )
)

(define-public (create-training-program (program-name (string-ascii 256)) (staff-count uint) (modules-count uint))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (let ((program-id (var-get total-trainings)))
      (map-set training-programs
        { program-id: program-id }
        {
          program-name: program-name,
          staff-count: staff-count,
          modules-count: modules-count,
          completion-percentage: u0,
          status: "planning"
        }
      )
      (var-set total-trainings (+ (var-get total-trainings) u1))
      (ok program-id)
    )
  )
)

(define-public (update-training-progress (program-id uint) (completion-pct uint))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (asserts! (<= completion-pct u100) (err u102))
    (match (map-get? training-programs { program-id: program-id })
      program
        (begin
          (map-set training-programs
            { program-id: program-id }
            (merge program
              {
                completion-percentage: completion-pct,
                status: (if (is-eq completion-pct u100) "completed" "in-progress")
              }
            )
          )
          (ok true)
        )
      (err u103)
    )
  )
)

(define-public (create-optimization-initiative (initiative-name (string-ascii 256)) (description (string-ascii 500)) (priority uint) (expected-impact (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (asserts! (<= priority u10) (err u102))
    (let ((initiative-id (var-get total-initiatives)))
      (map-set optimization-initiatives
        { initiative-id: initiative-id }
        {
          initiative-name: initiative-name,
          description: description,
          priority-level: priority,
          expected-impact: expected-impact,
          status: "proposed"
        }
      )
      (var-set total-initiatives (+ (var-get total-initiatives) u1))
      (ok initiative-id)
    )
  )
)

(define-public (approve-initiative (initiative-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get coordinator-principal)) (err u100))
    (match (map-get? optimization-initiatives { initiative-id: initiative-id })
      initiative
        (begin
          (map-set optimization-initiatives
            { initiative-id: initiative-id }
            (merge initiative { status: "approved" })
          )
          (ok true)
        )
      (err u104)
    )
  )
)

(define-read-only (get-system-selection (selection-id uint))
  (map-get? system-selections { selection-id: selection-id })
)

(define-read-only (get-migration-task (migration-id uint))
  (map-get? data-migration-tasks { migration-id: migration-id })
)

(define-read-only (get-training-program (program-id uint))
  (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-optimization-initiative (initiative-id uint))
  (map-get? optimization-initiatives { initiative-id: initiative-id })
)

(define-read-only (get-total-selections)
  (var-get total-selections)
)

(define-read-only (get-total-migrations)
  (var-get total-migrations)
)

(define-read-only (get-total-trainings)
  (var-get total-trainings)
)

(define-read-only (get-total-initiatives)
  (var-get total-initiatives)
)

