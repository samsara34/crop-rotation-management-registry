;; title: crop_rotation_management_registry
;; version: 1.0.0
;; summary: Smart contract for Crop Rotation Management Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-map farms
  { farm-id: uint }
  { owner: principal, name: (string-ascii 100), location: (string-ascii 100), created-at: uint }
)

(define-map crop-plots
  { plot-id: uint }
  { farm-id: uint, current-crop: (string-ascii 50), season: uint, planted-at: uint, owner: principal }
)

(define-map rotation-schedules
  { schedule-id: uint }
  { farm-id: uint, crops: (list 10 (string-ascii 50)), current-index: uint, owner: principal }
)

(define-data-var next-farm-id uint u0)
(define-data-var next-plot-id uint u0)
(define-data-var next-schedule-id uint u0)

(define-public (register-farm (name (string-ascii 100)) (location (string-ascii 100)))
  (let ((farm-id (var-get next-farm-id)))
    (map-set farms { farm-id: farm-id } { owner: tx-sender, name: name, location: location, created-at: burn-block-height })
    (var-set next-farm-id (+ farm-id u1))
    (ok farm-id)
  )
)

(define-public (add-crop-plot (farm-id uint) (crop (string-ascii 50)))
  (let ((plot-id (var-get next-plot-id)))
    (match (map-get? farms { farm-id: farm-id })
      farm (if (is-eq (get owner farm) tx-sender)
        (begin
          (map-set crop-plots { plot-id: plot-id } { farm-id: farm-id, current-crop: crop, season: u1, planted-at: burn-block-height, owner: tx-sender })
          (var-set next-plot-id (+ plot-id u1))
          (ok plot-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-crop (plot-id uint) (new-crop (string-ascii 50)))
  (match (map-get? crop-plots { plot-id: plot-id })
    plot (if (is-eq (get owner plot) tx-sender)
      (begin
        (map-set crop-plots { plot-id: plot-id } (merge plot { current-crop: new-crop, season: (+ (get season plot) u1), planted-at: burn-block-height }))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (create-rotation-schedule (farm-id uint) (crops (list 10 (string-ascii 50))))
  (let ((schedule-id (var-get next-schedule-id)))
    (match (map-get? farms { farm-id: farm-id })
      farm (if (is-eq (get owner farm) tx-sender)
        (begin
          (map-set rotation-schedules { schedule-id: schedule-id } { farm-id: farm-id, crops: crops, current-index: u0, owner: tx-sender })
          (var-set next-schedule-id (+ schedule-id u1))
          (ok schedule-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (advance-rotation (schedule-id uint))
  (match (map-get? rotation-schedules { schedule-id: schedule-id })
    schedule (if (is-eq (get owner schedule) tx-sender)
      (let ((crop-list (get crops schedule)) (current-idx (get current-index schedule)))
        (if (< current-idx (- (len crop-list) u1))
          (begin
            (map-set rotation-schedules { schedule-id: schedule-id } (merge schedule { current-index: (+ current-idx u1) }))
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-farm (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-crop-plot (plot-id uint))
  (map-get? crop-plots { plot-id: plot-id })
)

(define-read-only (get-rotation-schedule (schedule-id uint))
  (map-get? rotation-schedules { schedule-id: schedule-id })
)
