;; walking-groups.clar
;; Core contract for managing walking group meetups with route planning and safety features

(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_TIME (err u400))
(define-constant ERR_ALREADY_JOINED (err u409))

(define-map walking-groups
  { group-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    route-name: (string-ascii 100),
    start-location: (string-ascii 200),
    scheduled-time: uint,
    pace-level: uint, ;; 1=slow, 2=moderate, 3=fast
    max-participants: uint,
    current-participants: uint,
    status: (string-ascii 20) ;; "scheduled", "active", "completed", "cancelled"
  })

(define-map group-participants
  { group-id: uint, participant: principal }
  { joined-at: uint, pace-preference: uint })

(define-map safety-checkins
  { group-id: uint, participant: principal }
  { last-checkin: uint, location-hash: (buff 32) })

(define-data-var next-group-id uint u1)

(define-public (create-walking-group
  (title (string-ascii 100))
  (route-name (string-ascii 100))
  (start-location (string-ascii 200))
  (scheduled-time uint)
  (pace-level uint)
  (max-participants uint))
  (let ((group-id (var-get next-group-id)))
    (asserts! (and (>= pace-level u1) (<= pace-level u3)) ERR_INVALID_TIME)
    (asserts! (> scheduled-time stacks-block-height) ERR_INVALID_TIME)
    (asserts! (and (> max-participants u0) (<= max-participants u50)) ERR_INVALID_TIME)

    (map-set walking-groups { group-id: group-id }
      {
        organizer: tx-sender,
        title: title,
        route-name: route-name,
        start-location: start-location,
        scheduled-time: scheduled-time,
        pace-level: pace-level,
        max-participants: max-participants,
        current-participants: u0,
        status: "scheduled"
      })

    (var-set next-group-id (+ group-id u1))
    (ok group-id)))

(define-public (join-group (group-id uint) (pace-preference uint))
  (match (map-get? walking-groups { group-id: group-id })
    group-data
    (begin
      (asserts! (is-none (map-get? group-participants { group-id: group-id, participant: tx-sender })) ERR_ALREADY_JOINED)
      (asserts! (< (get current-participants group-data) (get max-participants group-data)) ERR_INVALID_TIME)
      (asserts! (is-eq (get status group-data) "scheduled") ERR_INVALID_TIME)
      (asserts! (and (>= pace-preference u1) (<= pace-preference u3)) ERR_INVALID_TIME)

      (map-set group-participants
        { group-id: group-id, participant: tx-sender }
        { joined-at: stacks-block-height, pace-preference: pace-preference })

      (map-set walking-groups { group-id: group-id }
        (merge group-data { current-participants: (+ (get current-participants group-data) u1) }))

      (ok true))
    ERR_NOT_FOUND))

(define-public (start-group (group-id uint))
  (match (map-get? walking-groups { group-id: group-id })
    group-data
    (begin
      (asserts! (is-eq tx-sender (get organizer group-data)) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status group-data) "scheduled") ERR_INVALID_TIME)

      (map-set walking-groups { group-id: group-id }
        (merge group-data { status: "active" }))
      (ok true))
    ERR_NOT_FOUND))

(define-public (safety-checkin (group-id uint) (location-hash (buff 32)))
  (match (map-get? walking-groups { group-id: group-id })
    group-data
    (begin
      (asserts! (is-eq (get status group-data) "active") ERR_INVALID_TIME)
      (asserts! (is-some (map-get? group-participants { group-id: group-id, participant: tx-sender })) ERR_UNAUTHORIZED)

      (map-set safety-checkins
        { group-id: group-id, participant: tx-sender }
        { last-checkin: stacks-block-height, location-hash: location-hash })
      (ok true))
    ERR_NOT_FOUND))

(define-public (complete-group (group-id uint))
  (match (map-get? walking-groups { group-id: group-id })
    group-data
    (begin
      (asserts! (is-eq tx-sender (get organizer group-data)) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status group-data) "active") ERR_INVALID_TIME)

      (map-set walking-groups { group-id: group-id }
        (merge group-data { status: "completed" }))
      (ok true))
    ERR_NOT_FOUND))

(define-read-only (get-group-details (group-id uint))
  (map-get? walking-groups { group-id: group-id }))

(define-read-only (get-participant-info (group-id uint) (participant principal))
  (map-get? group-participants { group-id: group-id, participant: participant }))

(define-read-only (get-last-checkin (group-id uint) (participant principal))
  (map-get? safety-checkins { group-id: group-id, participant: participant }))

(define-read-only (get-pace-matched-groups (preferred-pace uint))
  (ok preferred-pace)) ;; Simplified for this iteration
