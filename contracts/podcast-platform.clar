
(define-constant PRODUCER_FEE u250)
(define-constant RECORDING_COORDINATOR_FEE u150)
(define-constant EDITOR_FEE u200)
(define-constant MAX_EPISODES_PER_SHOW u365)

(define-data-var show-id-nonce uint u0)
(define-data-var episode-id-nonce uint u0)
(define-data-var active-shows uint u0)

(define-map shows
  { id: uint }
  {
    owner: principal,
    title: (string-ascii 256),
    description: (string-ascii 512),
    status: (string-ascii 32),
    created-at: uint,
    episode-count: uint,
    production-company: principal
  }
)

(define-map episodes
  { id: uint }
  {
    show-id: uint,
    title: (string-ascii 256),
    status: (string-ascii 32),
    recording-date: uint,
    editor-assigned: principal,
    distribution-complete: bool,
    created-at: uint
  }
)

(define-map show-hosts
  { show-id: uint, host: principal }
  { role: (string-ascii 64) }
)

(define-map editor-assignments
  { episode-id: uint }
  {
    editor: principal,
    assigned-at: uint,
    completed-at: (optional uint)
  }
)

(define-map distribution-channels
  { episode-id: uint, channel: (string-ascii 64) }
  {
    distributed-at: uint,
    metadata: (string-ascii 256)
  }
)

(define-public (create-show (title (string-ascii 256)) (description (string-ascii 512)) (production-company principal))
  (let ((show-id (var-get show-id-nonce)))
    (if (> (len title) u0)
      (begin
        (map-insert shows
          { id: show-id }
          {
            owner: tx-sender,
            title: title,
            description: description,
            status: "active",
            created-at: u0,
            episode-count: u0,
            production-company: production-company
          }
        )
        (var-set show-id-nonce (+ show-id u1))
        (var-set active-shows (+ (var-get active-shows) u1))
        (ok show-id)
      )
      (err u1)
    )
  )
)

(define-public (add-host-to-show (show-id uint) (host principal) (role (string-ascii 64)))
  (match (map-get? shows { id: show-id })
    show-data
      (if (is-eq (get owner show-data) tx-sender)
        (begin
          (map-insert show-hosts
            { show-id: show-id, host: host }
            { role: role }
          )
          (ok true)
        )
        (err u2)
      )
    (err u3)
  )
)

(define-public (schedule-episode (show-id uint) (title (string-ascii 256)) (recording-date uint))
  (match (map-get? shows { id: show-id })
    show-data
      (if (and
            (is-eq (get owner show-data) tx-sender)
            (< (get episode-count show-data) MAX_EPISODES_PER_SHOW)
          )
        (let ((episode-id (var-get episode-id-nonce)))
          (map-insert episodes
            { id: episode-id }
            {
              show-id: show-id,
              title: title,
              status: "scheduled",
              recording-date: recording-date,
              editor-assigned: tx-sender,
              distribution-complete: false,
              created-at: u0
            }
          )
          (map-set shows
            { id: show-id }
            (merge show-data { episode-count: (+ (get episode-count show-data) u1) })
          )
          (var-set episode-id-nonce (+ episode-id u1))
          (ok episode-id)
        )
        (err u4)
      )
    (err u5)
  )
)

(define-public (assign-editor (episode-id uint) (editor principal))
  (match (map-get? episodes { id: episode-id })
    episode-data
      (let ((show-id (get show-id episode-data)))
        (match (map-get? shows { id: show-id })
          show-data
            (if (is-eq (get owner show-data) tx-sender)
              (begin
                (map-set episodes
                  { id: episode-id }
                  (merge episode-data { editor-assigned: editor })
                )
                (map-insert editor-assignments
                  { episode-id: episode-id }
                  {
                    editor: editor,
                    assigned-at: u0,
                    completed-at: none
                  }
                )
                (ok true)
              )
              (err u6)
            )
          (err u7)
        )
      )
    (err u8)
  )
)

(define-public (mark-episode-recorded (episode-id uint))
  (match (map-get? episodes { id: episode-id })
    episode-data
      (begin
        (map-set episodes
          { id: episode-id }
          (merge episode-data { status: "recorded" })
        )
        (ok true)
      )
    (err u9)
  )
)

(define-public (mark-episode-edited (episode-id uint))
  (match (map-get? editor-assignments { episode-id: episode-id })
    assignment-data
      (if (is-eq (get editor assignment-data) tx-sender)
        (match (map-get? episodes { id: episode-id })
          episode-data
            (begin
              (map-set editor-assignments
                { episode-id: episode-id }
                (merge assignment-data { completed-at: (some u0) })
              )
              (map-set episodes
                { id: episode-id }
                (merge episode-data { status: "edited" })
              )
              (ok true)
            )
          (err u10)
        )
        (err u11)
      )
    (err u12)
  )
)

(define-public (add-distribution-channel (episode-id uint) (channel (string-ascii 64)) (metadata (string-ascii 256)))
  (match (map-get? episodes { id: episode-id })
    episode-data
      (let ((show-id (get show-id episode-data)))
        (match (map-get? shows { id: show-id })
          show-data
            (if (is-eq (get owner show-data) tx-sender)
              (begin
                (map-insert distribution-channels
                  { episode-id: episode-id, channel: channel }
                  {
                    distributed-at: u0,
                    metadata: metadata
                  }
                )
                (ok true)
              )
              (err u13)
            )
          (err u14)
        )
      )
    (err u15)
  )
)

(define-public (mark-distribution-complete (episode-id uint))
  (match (map-get? episodes { id: episode-id })
    episode-data
      (let ((show-id (get show-id episode-data)))
        (match (map-get? shows { id: show-id })
          show-data
            (if (is-eq (get owner show-data) tx-sender)
              (begin
                (map-set episodes
                  { id: episode-id }
                  (merge episode-data { distribution-complete: true, status: "distributed" })
                )
                (ok true)
              )
              (err u16)
            )
          (err u17)
        )
      )
    (err u18)
  )
)

(define-public (get-show-details (show-id uint))
  (match (map-get? shows { id: show-id })
    show-data (ok show-data)
    (err u19)
  )
)

(define-public (get-episode-details (episode-id uint))
  (match (map-get? episodes { id: episode-id })
    episode-data (ok episode-data)
    (err u20)
  )
)

(define-read-only (get-total-shows) (var-get active-shows))

