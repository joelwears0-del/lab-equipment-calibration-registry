;; title: lab_equipment_calibration_registry
;; version: 1.0.0
;; summary: Smart contract for Lab Equipment Calibration Registry

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DATE u400)

(define-data-var next-equipment-id uint u0)

(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 128),
    equipment-type: (string-ascii 64),
    owner: principal,
    created-at: uint
  }
)

(define-map calibrations
  { equipment-id: uint, calibration-id: uint }
  {
    calibration-date: uint,
    next-due-date: uint,
    technician: principal,
    status: (string-ascii 32),
    details: (string-ascii 256)
  }
)

(define-map calibration-count
  { equipment-id: uint }
  { count: uint }
)

(define-public (register-equipment (name (string-ascii 128)) (equipment-type (string-ascii 64)))
  (let ((equipment-id (var-get next-equipment-id)))
    (map-set equipment
      { equipment-id: equipment-id }
      {
        name: name,
        equipment-type: equipment-type,
        owner: tx-sender,
        created-at: burn-block-height
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (record-calibration
  (equipment-id uint)
  (next-due-date uint)
  (status (string-ascii 32))
  (details (string-ascii 256))
)
  (let (
    (equipment-data (map-get? equipment { equipment-id: equipment-id }))
    (cal-count (default-to { count: u0 } (map-get? calibration-count { equipment-id: equipment-id })))
  )
    (match equipment-data
      equipment-info
      (if (is-eq (get owner equipment-info) tx-sender)
        (let ((cal-id (get count cal-count)))
          (map-set calibrations
            { equipment-id: equipment-id, calibration-id: cal-id }
            {
              calibration-date: burn-block-height,
              next-due-date: next-due-date,
              technician: tx-sender,
              status: status,
              details: details
            }
          )
          (map-set calibration-count
            { equipment-id: equipment-id }
            { count: (+ cal-id u1) }
          )
          (ok cal-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-calibration-status
  (equipment-id uint)
  (calibration-id uint)
  (new-status (string-ascii 32))
)
  (let ((cal (map-get? calibrations { equipment-id: equipment-id, calibration-id: calibration-id })))
    (match cal
      calibration-data
      (if (is-eq (get technician calibration-data) tx-sender)
        (begin
          (map-set calibrations
            { equipment-id: equipment-id, calibration-id: calibration-id }
            (merge calibration-data { status: new-status })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-calibration (equipment-id uint) (calibration-id uint))
  (map-get? calibrations { equipment-id: equipment-id, calibration-id: calibration-id })
)

(define-read-only (get-calibration-count (equipment-id uint))
  (default-to { count: u0 } (map-get? calibration-count { equipment-id: equipment-id }))
)
