;; Healthcare Supply Chain - Supply Chain Tracker Contract
;; Manages shipment tracking, custody transfers, and cold chain monitoring

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_OWNER_ONLY (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_PARAMS (err u103))
(define-constant ERR_UNAUTHORIZED (err u104))
(define-constant ERR_INVALID_STATUS (err u105))
(define-constant ERR_TEMPERATURE_EXCURSION (err u106))

;; Data Variables
(define-data-var contract-owner principal CONTRACT_OWNER)
(define-data-var next-shipment-id uint u1)
(define-data-var next-checkpoint-id uint u1)

;; Data Maps
(define-map shipments
    { shipment-id: uint }
    {
        batch-id: uint,
        sender: principal,
        receiver: principal,
        origin: (string-ascii 100),
        destination: (string-ascii 100),
        shipment-date: uint,
        expected-delivery: uint,
        actual-delivery: (optional uint),
        status: (string-ascii 20), ;; created, in-transit, delivered, returned
        temperature-range: {min-temp: int, max-temp: int},
        requires-cold-chain: bool,
        carrier: principal,
        tracking-number: (string-ascii 50)
    })

(define-map shipment-checkpoints
    { checkpoint-id: uint }
    {
        shipment-id: uint,
        location: (string-ascii 100),
        timestamp: uint,
        temperature: int,
        humidity: uint,
        handler: principal,
        notes: (string-ascii 200),
        checkpoint-type: (string-ascii 30) ;; pickup, transit, delivery, exception
    })

(define-map custody-chain
    { shipment-id: uint, sequence: uint }
    {
        from-party: principal,
        to-party: principal,
        transfer-time: uint,
        transfer-location: (string-ascii 100),
        verification-signature: (string-ascii 200),
        documentation: (string-ascii 200)
    })

(define-map authorized-carriers
    { carrier: principal }
    {
        name: (string-ascii 100),
        license-number: (string-ascii 50),
        registration-date: uint,
        specializations: (list 10 (string-ascii 50)), ;; cold-chain, hazmat, medical-device
        compliance-rating: uint,
        is-authorized: bool
    })

(define-map temperature-monitoring
    { shipment-id: uint, reading-id: uint }
    {
        timestamp: uint,
        temperature: int,
        location: (string-ascii 100),
        sensor-id: (string-ascii 50),
        is-compliant: bool,
        deviation-severity: (string-ascii 20) ;; none, minor, major, critical
    })

(define-map delivery-confirmations
    { shipment-id: uint }
    {
        recipient: principal,
        delivery-time: uint,
        delivery-location: (string-ascii 100),
        condition-on-arrival: (string-ascii 50), ;; good, damaged, tampered
        signature: (string-ascii 200),
        photos: (list 5 (string-ascii 100)),
        acceptance-status: (string-ascii 20) ;; accepted, rejected, partial
    })

;; Authorization Functions
(define-read-only (is-contract-owner)
    (is-eq tx-sender (var-get contract-owner)))

(define-public (set-contract-owner (new-owner principal))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (ok (var-set contract-owner new-owner))))

;; Carrier Management
(define-public (register-carrier 
    (carrier principal) 
    (name (string-ascii 100)) 
    (license-number (string-ascii 50))
    (specializations (list 10 (string-ascii 50))))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (asserts! (is-none (map-get? authorized-carriers {carrier: carrier})) ERR_ALREADY_EXISTS)
        (ok (map-set authorized-carriers
            {carrier: carrier}
            {
                name: name,
                license-number: license-number,
                registration-date: block-height,
                specializations: specializations,
                compliance-rating: u100,
                is-authorized: true
            }))))

(define-public (update-carrier-rating (carrier principal) (rating uint))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (asserts! (is-some (map-get? authorized-carriers {carrier: carrier})) ERR_NOT_FOUND)
        (asserts! (<= rating u100) ERR_INVALID_PARAMS)
        (ok (map-set authorized-carriers
            {carrier: carrier}
            (merge 
                (unwrap-panic (map-get? authorized-carriers {carrier: carrier}))
                {compliance-rating: rating})))))

;; Shipment Creation and Management
(define-public (create-shipment
    (batch-id uint)
    (receiver principal)
    (destination (string-ascii 100))
    (expected-delivery uint)
    (min-temp int)
    (max-temp int)
    (requires-cold-chain bool)
    (carrier principal)
    (tracking-number (string-ascii 50)))
    (let
        ((shipment-id (var-get next-shipment-id))
         (carrier-info (map-get? authorized-carriers {carrier: carrier})))
        (asserts! (is-some carrier-info) ERR_UNAUTHORIZED)
        (asserts! (get is-authorized (unwrap-panic carrier-info)) ERR_UNAUTHORIZED)
        (asserts! (> expected-delivery block-height) ERR_INVALID_PARAMS)
        (map-set shipments
            {shipment-id: shipment-id}
            {
                batch-id: batch-id,
                sender: tx-sender,
                receiver: receiver,
                origin: "Manufacturing Facility", ;; Would be dynamic in production
                destination: destination,
                shipment-date: block-height,
                expected-delivery: expected-delivery,
                actual-delivery: none,
                status: "created",
                temperature-range: {min-temp: min-temp, max-temp: max-temp},
                requires-cold-chain: requires-cold-chain,
                carrier: carrier,
                tracking-number: tracking-number
            })
        (var-set next-shipment-id (+ shipment-id u1))
        (ok shipment-id)))

(define-public (update-shipment-status (shipment-id uint) (status (string-ascii 20)))
    (let
        ((shipment-info (map-get? shipments {shipment-id: shipment-id})))
        (asserts! (is-some shipment-info) ERR_NOT_FOUND)
        (asserts! (or 
            (is-eq tx-sender (get sender (unwrap-panic shipment-info)))
            (is-eq tx-sender (get carrier (unwrap-panic shipment-info)))
            (is-eq tx-sender (get receiver (unwrap-panic shipment-info))))
            ERR_UNAUTHORIZED)
        (ok (map-set shipments
            {shipment-id: shipment-id}
            (merge 
                (unwrap-panic shipment-info)
                {status: status})))))

;; Checkpoint Management
(define-public (add-checkpoint
    (shipment-id uint)
    (location (string-ascii 100))
    (temperature int)
    (humidity uint)
    (notes (string-ascii 200))
    (checkpoint-type (string-ascii 30)))
    (let
        ((checkpoint-id (var-get next-checkpoint-id))
         (shipment-info (map-get? shipments {shipment-id: shipment-id})))
        (asserts! (is-some shipment-info) ERR_NOT_FOUND)
        (asserts! (or 
            (is-eq tx-sender (get carrier (unwrap-panic shipment-info)))
            (is-eq tx-sender (get sender (unwrap-panic shipment-info))))
            ERR_UNAUTHORIZED)
        (map-set shipment-checkpoints
            {checkpoint-id: checkpoint-id}
            {
                shipment-id: shipment-id,
                location: location,
                timestamp: block-height,
                temperature: temperature,
                humidity: humidity,
                handler: tx-sender,
                notes: notes,
                checkpoint-type: checkpoint-type
            })
        (var-set next-checkpoint-id (+ checkpoint-id u1))
        (ok checkpoint-id)))

;; Custody Chain Management
(define-public (transfer-custody
    (shipment-id uint)
    (to-party principal)
    (transfer-location (string-ascii 100))
    (verification-signature (string-ascii 200))
    (documentation (string-ascii 200)))
    (let
        ((shipment-info (map-get? shipments {shipment-id: shipment-id}))
         (sequence u1)) ;; Would track actual sequence in production
        (asserts! (is-some shipment-info) ERR_NOT_FOUND)
        (asserts! (or 
            (is-eq tx-sender (get sender (unwrap-panic shipment-info)))
            (is-eq tx-sender (get carrier (unwrap-panic shipment-info))))
            ERR_UNAUTHORIZED)
        (ok (map-set custody-chain
            {shipment-id: shipment-id, sequence: sequence}
            {
                from-party: tx-sender,
                to-party: to-party,
                transfer-time: block-height,
                transfer-location: transfer-location,
                verification-signature: verification-signature,
                documentation: documentation
            }))))

;; Temperature Monitoring
(define-public (record-temperature
    (shipment-id uint)
    (temperature int)
    (location (string-ascii 100))
    (sensor-id (string-ascii 50)))
    (let
        ((shipment-info (map-get? shipments {shipment-id: shipment-id}))
         (reading-id u1) ;; Would be sequential in production
         (temp-range (get temperature-range (unwrap-panic shipment-info)))
         (is-compliant (and 
             (>= temperature (get min-temp temp-range))
             (<= temperature (get max-temp temp-range))))
         (deviation-severity 
             (if is-compliant 
                 "none"
                 (if (get requires-cold-chain (unwrap-panic shipment-info))
                     "critical"
                     "minor"))))
        (asserts! (is-some shipment-info) ERR_NOT_FOUND)
        (asserts! (is-eq tx-sender (get carrier (unwrap-panic shipment-info))) ERR_UNAUTHORIZED)
        (map-set temperature-monitoring
            {shipment-id: shipment-id, reading-id: reading-id}
            {
                timestamp: block-height,
                temperature: temperature,
                location: location,
                sensor-id: sensor-id,
                is-compliant: is-compliant,
                deviation-severity: deviation-severity
            })
        (if (not is-compliant)
            (map-set shipments
                {shipment-id: shipment-id}
                (merge 
                    (unwrap-panic shipment-info)
                    {status: "temperature-alert"}))
            (ok true))
        (ok reading-id)))

;; Delivery Confirmation
(define-public (confirm-delivery
    (shipment-id uint)
    (delivery-location (string-ascii 100))
    (condition-on-arrival (string-ascii 50))
    (signature (string-ascii 200))
    (photos (list 5 (string-ascii 100)))
    (acceptance-status (string-ascii 20)))
    (let
        ((shipment-info (map-get? shipments {shipment-id: shipment-id})))
        (asserts! (is-some shipment-info) ERR_NOT_FOUND)
        (asserts! (is-eq tx-sender (get receiver (unwrap-panic shipment-info))) ERR_UNAUTHORIZED)
        (map-set delivery-confirmations
            {shipment-id: shipment-id}
            {
                recipient: tx-sender,
                delivery-time: block-height,
                delivery-location: delivery-location,
                condition-on-arrival: condition-on-arrival,
                signature: signature,
                photos: photos,
                acceptance-status: acceptance-status
            })
        (map-set shipments
            {shipment-id: shipment-id}
            (merge 
                (unwrap-panic shipment-info)
                {
                    status: "delivered",
                    actual-delivery: (some block-height)
                }))
        (ok true)))

;; Read-only Functions
(define-read-only (get-shipment (shipment-id uint))
    (map-get? shipments {shipment-id: shipment-id}))

(define-read-only (get-checkpoint (checkpoint-id uint))
    (map-get? shipment-checkpoints {checkpoint-id: checkpoint-id}))

(define-read-only (get-custody-record (shipment-id uint) (sequence uint))
    (map-get? custody-chain {shipment-id: shipment-id, sequence: sequence}))

(define-read-only (get-carrier-info (carrier principal))
    (map-get? authorized-carriers {carrier: carrier}))

(define-read-only (get-temperature-reading (shipment-id uint) (reading-id uint))
    (map-get? temperature-monitoring {shipment-id: shipment-id, reading-id: reading-id}))

(define-read-only (get-delivery-confirmation (shipment-id uint))
    (map-get? delivery-confirmations {shipment-id: shipment-id}))

(define-read-only (is-shipment-compliant (shipment-id uint))
    (let
        ((shipment-info (get-shipment shipment-id)))
        (if (is-some shipment-info)
            (not (is-eq (get status (unwrap-panic shipment-info)) "temperature-alert"))
            false)))

(define-read-only (get-shipment-duration (shipment-id uint))
    (let
        ((shipment-info (get-shipment shipment-id)))
        (if (is-some shipment-info)
            (let
                ((start (get shipment-date (unwrap-panic shipment-info)))
                 (end (get actual-delivery (unwrap-panic shipment-info))))
                (if (is-some end)
                    (some (- (unwrap-panic end) start))
                    none))
            none)))

(define-read-only (is-delivery-on-time (shipment-id uint))
    (let
        ((shipment-info (get-shipment shipment-id)))
        (if (is-some shipment-info)
            (let
                ((expected (get expected-delivery (unwrap-panic shipment-info)))
                 (actual (get actual-delivery (unwrap-panic shipment-info))))
                (if (is-some actual)
                    (<= (unwrap-panic actual) expected)
                    false))
            false)))

(define-read-only (get-next-shipment-id)
    (var-get next-shipment-id))

(define-read-only (get-next-checkpoint-id)
    (var-get next-checkpoint-id))