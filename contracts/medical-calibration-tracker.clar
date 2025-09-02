
;; title: medical-calibration-tracker
;; version: 1.0.0
;; summary: Medical Device Calibration Tracking System
;; description: Hospital equipment management system with maintenance schedules,
;;              calibration records, and regulatory compliance verification

;; constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-DEVICE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-CALIBRATION (err u102))
(define-constant ERR-EXPIRED-CERTIFICATION (err u103))
(define-constant ERR-INVALID-STATUS (err u104))

;; Device status constants
(define-constant STATUS-OPERATIONAL u1)
(define-constant STATUS-MAINTENANCE u2)
(define-constant STATUS-OUT-OF-SERVICE u3)
(define-constant STATUS-CALIBRATION-DUE u4)

;; data vars
(define-data-var contract-owner principal tx-sender)
(define-data-var device-counter uint u0)
(define-data-var calibration-counter uint u0)

;; data maps
(define-map devices
    uint
    {
        device-id: (string-ascii 50),
        device-type: (string-ascii 100),
        manufacturer: (string-ascii 100),
        model: (string-ascii 50),
        serial-number: (string-ascii 50),
        department: (string-ascii 50),
        purchase-date: uint,
        last-calibration: uint,
        next-calibration: uint,
        calibration-interval: uint, ;; in days
        status: uint,
        compliance-standard: (string-ascii 50),
        created-by: principal,
        created-at: uint
    }
)

(define-map calibration-records
    uint
    {
        device-key: uint,
        calibration-date: uint,
        performed-by: principal,
        technician-certification: (string-ascii 100),
        calibration-standard: (string-ascii 50),
        results: (string-ascii 200),
        passed: bool,
        next-due-date: uint,
        regulatory-body: (string-ascii 50),
        certificate-number: (string-ascii 50),
        notes: (string-ascii 500)
    }
)

(define-map authorized-technicians principal bool)
(define-map authorized-managers principal bool)

;; public functions

;; Grant technician authorization
(define-public (authorize-technician (technician principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        (ok (map-set authorized-technicians technician true))
    )
)

;; Grant manager authorization
(define-public (authorize-manager (manager principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        (ok (map-set authorized-managers manager true))
    )
)

;; Register new medical device
(define-public (register-device 
    (device-id (string-ascii 50))
    (device-type (string-ascii 100))
    (manufacturer (string-ascii 100))
    (model (string-ascii 50))
    (serial-number (string-ascii 50))
    (department (string-ascii 50))
    (purchase-date uint)
    (calibration-interval uint)
    (compliance-standard (string-ascii 50))
)
    (let (
        (new-device-key (+ (var-get device-counter) u1))
        (current-time stacks-block-height)
    )
        (asserts! (or 
            (default-to false (map-get? authorized-managers tx-sender))
            (is-eq tx-sender (var-get contract-owner))
        ) ERR-UNAUTHORIZED)
        
        (map-set devices new-device-key {
            device-id: device-id,
            device-type: device-type,
            manufacturer: manufacturer,
            model: model,
            serial-number: serial-number,
            department: department,
            purchase-date: purchase-date,
            last-calibration: u0,
            next-calibration: (+ current-time (* calibration-interval u100)), ;; use block intervals
            calibration-interval: calibration-interval,
            status: STATUS-OPERATIONAL,
            compliance-standard: compliance-standard,
            created-by: tx-sender,
            created-at: current-time
        })
        
        (var-set device-counter new-device-key)
        (ok new-device-key)
    )
)

;; Record calibration
(define-public (record-calibration
    (device-key uint)
    (technician-certification (string-ascii 100))
    (calibration-standard (string-ascii 50))
    (results (string-ascii 200))
    (passed bool)
    (regulatory-body (string-ascii 50))
    (certificate-number (string-ascii 50))
    (notes (string-ascii 500))
)
    (let (
        (device-data (unwrap! (map-get? devices device-key) ERR-DEVICE-NOT-FOUND))
        (current-time stacks-block-height)
        (next-due (+ current-time (* (get calibration-interval device-data) u100)))
        (new-calibration-key (+ (var-get calibration-counter) u1))
        (new-status (if passed STATUS-OPERATIONAL STATUS-OUT-OF-SERVICE))
    )
        (asserts! (default-to false (map-get? authorized-technicians tx-sender)) ERR-UNAUTHORIZED)
        
        ;; Record the calibration
        (map-set calibration-records new-calibration-key {
            device-key: device-key,
            calibration-date: current-time,
            performed-by: tx-sender,
            technician-certification: technician-certification,
            calibration-standard: calibration-standard,
            results: results,
            passed: passed,
            next-due-date: next-due,
            regulatory-body: regulatory-body,
            certificate-number: certificate-number,
            notes: notes
        })
        
        ;; Update device with latest calibration info
        (map-set devices device-key (merge device-data {
            last-calibration: current-time,
            next-calibration: next-due,
            status: new-status
        }))
        
        (var-set calibration-counter new-calibration-key)
        (ok new-calibration-key)
    )
)

;; Update device status
(define-public (update-device-status (device-key uint) (new-status uint))
    (let ((device-data (unwrap! (map-get? devices device-key) ERR-DEVICE-NOT-FOUND)))
        (asserts! (or 
            (default-to false (map-get? authorized-managers tx-sender))
            (default-to false (map-get? authorized-technicians tx-sender))
            (is-eq tx-sender (var-get contract-owner))
        ) ERR-UNAUTHORIZED)
        
        (asserts! (or 
            (is-eq new-status STATUS-OPERATIONAL)
            (is-eq new-status STATUS-MAINTENANCE)
            (is-eq new-status STATUS-OUT-OF-SERVICE)
            (is-eq new-status STATUS-CALIBRATION-DUE)
        ) ERR-INVALID-STATUS)
        
        (ok (map-set devices device-key (merge device-data { status: new-status })))
    )
)

;; Schedule maintenance
(define-public (schedule-maintenance (device-key uint))
    (update-device-status device-key STATUS-MAINTENANCE)
)

;; read only functions

;; Get device information
(define-read-only (get-device (device-key uint))
    (map-get? devices device-key)
)

;; Get calibration record
(define-read-only (get-calibration-record (calibration-key uint))
    (map-get? calibration-records calibration-key)
)

;; Check if device calibration is due
(define-read-only (is-calibration-due (device-key uint))
    (let (
        (device-data (unwrap! (map-get? devices device-key) ERR-DEVICE-NOT-FOUND))
        (current-time stacks-block-height)
    )
        (ok (>= current-time (get next-calibration device-data)))
    )
)

;; Get devices by status
(define-read-only (get-device-status (device-key uint))
    (match (map-get? devices device-key)
        device-data (ok (get status device-data))
        ERR-DEVICE-NOT-FOUND
    )
)

;; Check regulatory compliance
(define-read-only (check-compliance (device-key uint))
    (let (
        (device-data (unwrap! (map-get? devices device-key) ERR-DEVICE-NOT-FOUND))
        (current-time stacks-block-height)
        (calibration-overdue (>= current-time (get next-calibration device-data)))
        (device-operational (is-eq (get status device-data) STATUS-OPERATIONAL))
    )
        (ok {
            compliant: (and device-operational (not calibration-overdue)),
            calibration-overdue: calibration-overdue,
            operational: device-operational,
            last-calibration: (get last-calibration device-data),
            next-calibration: (get next-calibration device-data)
        })
    )
)

;; Get total device count
(define-read-only (get-device-count)
    (ok (var-get device-counter))
)

;; Get total calibration count
(define-read-only (get-calibration-count)
    (ok (var-get calibration-counter))
)

;; Check authorization status
(define-read-only (is-authorized-technician (technician principal))
    (default-to false (map-get? authorized-technicians technician))
)

(define-read-only (is-authorized-manager (manager principal))
    (default-to false (map-get? authorized-managers manager))
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (ok (var-get contract-owner))
)
