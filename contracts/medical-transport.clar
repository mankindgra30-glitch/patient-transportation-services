;; Medical Transport Platform Contract
;; Manages appointment scheduling, vehicle dispatch, insurance billing, and quality monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-booking-conflict (err u104))

;; Data Variables
(define-data-var next-transport-id uint u1)
(define-data-var next-vehicle-id uint u1)
(define-data-var next-billing-id uint u1)

;; Data Maps
(define-map transport-requests
    { transport-id: uint }
    {
        patient-name: (string-ascii 100),
        pickup-address: (string-ascii 200),
        destination-address: (string-ascii 200),
        appointment-time: uint,
        transport-type: (string-ascii 50),
        medical-requirements: (string-ascii 300),
        insurance-info: (string-ascii 100),
        status: (string-ascii 30),
        assigned-vehicle: (optional uint),
        requester-principal: principal
    }
)

(define-map vehicles
    { vehicle-id: uint }
    {
        vehicle-type: (string-ascii 50),
        license-plate: (string-ascii 20),
        capacity: uint,
        medical-equipment: (string-ascii 200),
        driver-name: (string-ascii 100),
        availability-status: (string-ascii 20),
        last-maintenance: uint,
        current-location: (string-ascii 200)
    }
)

(define-map billing-records
    { billing-id: uint }
    {
        transport-id: uint,
        insurance-provider: (string-ascii 100),
        billing-amount: uint,
        billing-date: uint,
        payment-status: (string-ascii 20),
        authorization-code: (string-ascii 50),
        processed-by: principal
    }
)

(define-map quality-reports
    { transport-id: uint }
    {
        service-rating: uint,
        driver-rating: uint,
        timeliness-rating: uint,
        cleanliness-rating: uint,
        feedback-comments: (string-ascii 500),
        report-date: uint,
        reported-by: principal
    }
)

;; Public Functions

;; Create transport request
(define-public (create-transport-request (patient-name (string-ascii 100)) (pickup-address (string-ascii 200)) (destination-address (string-ascii 200)) (appointment-time uint) (transport-type (string-ascii 50)) (medical-requirements (string-ascii 300)) (insurance-info (string-ascii 100)))
    (let ((transport-id (var-get next-transport-id)))
        (asserts! (> (len patient-name) u0) err-invalid-data)
        (asserts! (> (len pickup-address) u0) err-invalid-data)
        (asserts! (> (len destination-address) u0) err-invalid-data)
        (map-set transport-requests
            { transport-id: transport-id }
            {
                patient-name: patient-name,
                pickup-address: pickup-address,
                destination-address: destination-address,
                appointment-time: appointment-time,
                transport-type: transport-type,
                medical-requirements: medical-requirements,
                insurance-info: insurance-info,
                status: "pending",
                assigned-vehicle: none,
                requester-principal: tx-sender
            }
        )
        (var-set next-transport-id (+ transport-id u1))
        (ok transport-id)
    )
)

;; Register vehicle
(define-public (register-vehicle (vehicle-type (string-ascii 50)) (license-plate (string-ascii 20)) (capacity uint) (medical-equipment (string-ascii 200)) (driver-name (string-ascii 100)) (current-location (string-ascii 200)))
    (let ((vehicle-id (var-get next-vehicle-id)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> (len license-plate) u0) err-invalid-data)
        (asserts! (> capacity u0) err-invalid-data)
        (map-set vehicles
            { vehicle-id: vehicle-id }
            {
                vehicle-type: vehicle-type,
                license-plate: license-plate,
                capacity: capacity,
                medical-equipment: medical-equipment,
                driver-name: driver-name,
                availability-status: "available",
                last-maintenance: u0,
                current-location: current-location
            }
        )
        (var-set next-vehicle-id (+ vehicle-id u1))
        (ok vehicle-id)
    )
)

;; Assign vehicle to transport
(define-public (assign-vehicle (transport-id uint) (vehicle-id uint))
    (let ((transport-data (unwrap! (map-get? transport-requests { transport-id: transport-id }) err-not-found))
          (vehicle-data (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status transport-data) "pending") err-invalid-data)
        (asserts! (is-eq (get availability-status vehicle-data) "available") err-booking-conflict)
        
        ;; Update transport request
        (map-set transport-requests
            { transport-id: transport-id }
            (merge transport-data {
                status: "assigned",
                assigned-vehicle: (some vehicle-id)
            })
        )
        
        ;; Update vehicle status
        (map-set vehicles
            { vehicle-id: vehicle-id }
            (merge vehicle-data { availability-status: "assigned" })
        )
        (ok true)
    )
)

;; Process insurance billing
(define-public (process-billing (transport-id uint) (insurance-provider (string-ascii 100)) (billing-amount uint) (authorization-code (string-ascii 50)))
    (let ((billing-id (var-get next-billing-id))
          (transport-data (unwrap! (map-get? transport-requests { transport-id: transport-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> billing-amount u0) err-invalid-data)
        (map-set billing-records
            { billing-id: billing-id }
            {
                transport-id: transport-id,
                insurance-provider: insurance-provider,
                billing-amount: billing-amount,
                billing-date: u0,
                payment-status: "pending",
                authorization-code: authorization-code,
                processed-by: tx-sender
            }
        )
        (var-set next-billing-id (+ billing-id u1))
        (ok billing-id)
    )
)

;; Submit quality report
(define-public (submit-quality-report (transport-id uint) (service-rating uint) (driver-rating uint) (timeliness-rating uint) (cleanliness-rating uint) (feedback-comments (string-ascii 500)))
    (let ((transport-data (unwrap! (map-get? transport-requests { transport-id: transport-id }) err-not-found)))
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get requester-principal transport-data))) err-unauthorized)
        (asserts! (and (<= service-rating u5) (<= driver-rating u5) (<= timeliness-rating u5) (<= cleanliness-rating u5)) err-invalid-data)
        (map-set quality-reports
            { transport-id: transport-id }
            {
                service-rating: service-rating,
                driver-rating: driver-rating,
                timeliness-rating: timeliness-rating,
                cleanliness-rating: cleanliness-rating,
                feedback-comments: feedback-comments,
                report-date: u0,
                reported-by: tx-sender
            }
        )
        (ok true)
    )
)

;; Update transport status
(define-public (update-transport-status (transport-id uint) (new-status (string-ascii 30)))
    (let ((transport-data (unwrap! (map-get? transport-requests { transport-id: transport-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set transport-requests
            { transport-id: transport-id }
            (merge transport-data { status: new-status })
        )
        
        ;; If completed, free up the vehicle
        (if (is-eq new-status "completed")
            (match (get assigned-vehicle transport-data)
                vehicle-id (let ((vehicle-data (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found)))
                    (map-set vehicles
                        { vehicle-id: vehicle-id }
                        (merge vehicle-data { availability-status: "available" })
                    )
                    (ok true)
                )
                (ok true)
            )
            (ok true)
        )
    )
)

;; Update vehicle availability
(define-public (update-vehicle-status (vehicle-id uint) (new-status (string-ascii 20)) (new-location (string-ascii 200)))
    (let ((vehicle-data (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set vehicles
            { vehicle-id: vehicle-id }
            (merge vehicle-data {
                availability-status: new-status,
                current-location: new-location
            })
        )
        (ok true)
    )
)

;; Read-only functions

;; Get transport request
(define-read-only (get-transport-request (transport-id uint))
    (map-get? transport-requests { transport-id: transport-id })
)

;; Get vehicle details
(define-read-only (get-vehicle (vehicle-id uint))
    (map-get? vehicles { vehicle-id: vehicle-id })
)

;; Get billing record
(define-read-only (get-billing-record (billing-id uint))
    (map-get? billing-records { billing-id: billing-id })
)

;; Get quality report
(define-read-only (get-quality-report (transport-id uint))
    (map-get? quality-reports { transport-id: transport-id })
)

;; Get next transport ID
(define-read-only (get-next-transport-id)
    (var-get next-transport-id)
)

;; Get next vehicle ID
(define-read-only (get-next-vehicle-id)
    (var-get next-vehicle-id)
)

;; Get next billing ID
(define-read-only (get-next-billing-id)
    (var-get next-billing-id)
)


;; title: medical-transport
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

