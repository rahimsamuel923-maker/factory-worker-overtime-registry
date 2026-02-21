;; title: factory_worker_overtime_registry
;; version: 1.0.0
;; summary: Smart contract for Factory Worker Overtime Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-HOURS u400)
(define-constant ERR-WORKER-EXISTS u409)

(define-map workers
  { worker-id: uint }
  { name: (string-ascii 100), department: (string-ascii 50), active: bool })

(define-map overtime-records
  { record-id: uint }
  { worker-id: uint, hours: uint, date: uint, supervisor: principal, verified: bool })

(define-map worker-totals
  { worker-id: uint }
  { total-overtime-hours: uint, last-updated: uint })

(define-data-var next-worker-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-worker (name (string-ascii 100)) (department (string-ascii 50)))
  (let ((worker-id (var-get next-worker-id)))
    (if (map-insert workers { worker-id: worker-id } { name: name, department: department, active: true })
      (begin
        (var-set next-worker-id (+ worker-id u1))
        (map-insert worker-totals { worker-id: worker-id } { total-overtime-hours: u0, last-updated: burn-block-height })
        (ok worker-id))
      (err ERR-WORKER-EXISTS))))

(define-public (log-overtime (worker-id uint) (hours uint) (supervisor principal))
  (if (is-none (map-get? workers { worker-id: worker-id }))
    (err ERR-NOT-FOUND)
    (if (or (< hours u1) (> hours u24))
      (err ERR-INVALID-HOURS)
      (let ((record-id (var-get next-record-id)))
        (map-set overtime-records
          { record-id: record-id }
          { worker-id: worker-id, hours: hours, date: burn-block-height, supervisor: supervisor, verified: false })
        (var-set next-record-id (+ record-id u1))
        (ok record-id)))))

(define-public (verify-overtime (record-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? overtime-records { record-id: record-id })
      record
      (let ((worker-id (get worker-id record)))
        (map-set overtime-records { record-id: record-id } (merge record { verified: true }))
        (match (map-get? worker-totals { worker-id: worker-id })
          totals
          (begin
            (map-set worker-totals
              { worker-id: worker-id }
              { total-overtime-hours: (+ (get total-overtime-hours totals) (get hours record)), last-updated: burn-block-height })
            (ok true))
          (err ERR-NOT-FOUND)))
      (err ERR-NOT-FOUND))))

(define-public (deactivate-worker (worker-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? workers { worker-id: worker-id })
      worker
      (begin
        (map-set workers { worker-id: worker-id } (merge worker { active: false }))
        (ok true))
      (err ERR-NOT-FOUND))))

(define-read-only (get-worker (worker-id uint))
  (map-get? workers { worker-id: worker-id }))

(define-read-only (get-worker-overtime-total (worker-id uint))
  (map-get? worker-totals { worker-id: worker-id }))

(define-read-only (get-overtime-record (record-id uint))
  (map-get? overtime-records { record-id: record-id }))
