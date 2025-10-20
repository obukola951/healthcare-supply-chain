;; Healthcare Supply Chain - Product Registry Contract
;; Manages pharmaceutical product and medical device registration, authentication, and compliance

(impl-trait .sip-010-trait.sip-010-trait)

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_OWNER_ONLY (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_PARAMS (err u103))
(define-constant ERR_UNAUTHORIZED (err u104))
(define-constant ERR_EXPIRED (err u105))

;; Data Variables
(define-data-var contract-owner principal CONTRACT_OWNER)
(define-data-var next-product-id uint u1)
(define-data-var next-batch-id uint u1)

;; Data Maps
(define-map products
    { product-id: uint }
    {
        name: (string-ascii 100),
        manufacturer: principal,
        product-type: (string-ascii 50), ;; pharmaceutical, medical-device, diagnostic
        ndc-number: (string-ascii 50), ;; National Drug Code or Device ID
        registration-date: uint,
        approval-status: (string-ascii 20), ;; approved, pending, recalled
        regulatory-info: (string-ascii 200),
        is-active: bool
    })

(define-map product-batches
    { batch-id: uint }
    {
        product-id: uint,
        batch-number: (string-ascii 50),
        manufacture-date: uint,
        expiration-date: uint,
        quantity: uint,
        facility-location: (string-ascii 100),
        quality-control-passed: bool,
        certificates: (list 10 (string-ascii 100))
    })

(define-map certificates-of-analysis
    { batch-id: uint, certificate-id: uint }
    {
        issuer: principal,
        issue-date: uint,
        test-results: (string-ascii 500),
        compliance-status: (string-ascii 20),
        expiry-date: uint,
        digital-signature: (string-ascii 200)
    })

(define-map authorized-manufacturers
    { manufacturer: principal }
    {
        name: (string-ascii 100),
        license-number: (string-ascii 50),
        registration-date: uint,
        compliance-status: (string-ascii 20),
        facility-count: uint,
        is-authorized: bool
    })

(define-map regulatory-compliance
    { product-id: uint }
    {
        fda-approved: bool,
        gmp-certified: bool,
        iso-certified: bool,
        last-inspection: uint,
        compliance-score: uint,
        risk-category: (string-ascii 20)
    })

(define-map product-recalls
    { recall-id: uint }
    {
        product-id: uint,
        batch-ids: (list 50 uint),
        recall-date: uint,
        reason: (string-ascii 200),
        severity-level: (string-ascii 20), ;; class-1, class-2, class-3
        status: (string-ascii 20), ;; active, completed, terminated
        affected-units: uint
    })

;; Authorization Functions
(define-read-only (is-contract-owner)
    (is-eq tx-sender (var-get contract-owner)))

(define-public (set-contract-owner (new-owner principal))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (ok (var-set contract-owner new-owner))))

;; Manufacturer Management
(define-public (register-manufacturer (manufacturer principal) (name (string-ascii 100)) (license-number (string-ascii 50)))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (asserts! (is-none (map-get? authorized-manufacturers {manufacturer: manufacturer})) ERR_ALREADY_EXISTS)
        (ok (map-set authorized-manufacturers
            {manufacturer: manufacturer}
            {
                name: name,
                license-number: license-number,
                registration-date: block-height,
                compliance-status: "active",
                facility-count: u0,
                is-authorized: true
            }))))

(define-public (update-manufacturer-status (manufacturer principal) (status (string-ascii 20)))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (asserts! (is-some (map-get? authorized-manufacturers {manufacturer: manufacturer})) ERR_NOT_FOUND)
        (ok (map-set authorized-manufacturers
            {manufacturer: manufacturer}
            (merge 
                (unwrap-panic (map-get? authorized-manufacturers {manufacturer: manufacturer}))
                {compliance-status: status})))))

;; Product Registration
(define-public (register-product 
    (name (string-ascii 100))
    (product-type (string-ascii 50))
    (ndc-number (string-ascii 50))
    (regulatory-info (string-ascii 200)))
    (let
        ((product-id (var-get next-product-id))
         (manufacturer-info (map-get? authorized-manufacturers {manufacturer: tx-sender})))
        (asserts! (is-some manufacturer-info) ERR_UNAUTHORIZED)
        (asserts! (get is-authorized (unwrap-panic manufacturer-info)) ERR_UNAUTHORIZED)
        (map-set products
            {product-id: product-id}
            {
                name: name,
                manufacturer: tx-sender,
                product-type: product-type,
                ndc-number: ndc-number,
                registration-date: block-height,
                approval-status: "pending",
                regulatory-info: regulatory-info,
                is-active: true
            })
        (var-set next-product-id (+ product-id u1))
        (ok product-id)))

(define-public (approve-product (product-id uint))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (asserts! (is-some (map-get? products {product-id: product-id})) ERR_NOT_FOUND)
        (ok (map-set products
            {product-id: product-id}
            (merge 
                (unwrap-panic (map-get? products {product-id: product-id}))
                {approval-status: "approved"})))))

;; Batch Management
(define-public (register-batch
    (product-id uint)
    (batch-number (string-ascii 50))
    (manufacture-date uint)
    (expiration-date uint)
    (quantity uint)
    (facility-location (string-ascii 100)))
    (let
        ((batch-id (var-get next-batch-id))
         (product-info (map-get? products {product-id: product-id})))
        (asserts! (is-some product-info) ERR_NOT_FOUND)
        (asserts! (is-eq (get manufacturer (unwrap-panic product-info)) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get approval-status (unwrap-panic product-info)) "approved") ERR_UNAUTHORIZED)
        (asserts! (> expiration-date manufacture-date) ERR_INVALID_PARAMS)
        (map-set product-batches
            {batch-id: batch-id}
            {
                product-id: product-id,
                batch-number: batch-number,
                manufacture-date: manufacture-date,
                expiration-date: expiration-date,
                quantity: quantity,
                facility-location: facility-location,
                quality-control-passed: false,
                certificates: (list)
            })
        (var-set next-batch-id (+ batch-id u1))
        (ok batch-id)))

(define-public (update-batch-quality-control (batch-id uint) (passed bool))
    (let
        ((batch-info (map-get? product-batches {batch-id: batch-id}))
         (product-info (map-get? products {product-id: (default-to u0 (get product-id batch-info))})))
        (asserts! (is-some batch-info) ERR_NOT_FOUND)
        (asserts! (is-some product-info) ERR_NOT_FOUND)
        (asserts! (is-eq (get manufacturer (unwrap-panic product-info)) tx-sender) ERR_UNAUTHORIZED)
        (ok (map-set product-batches
            {batch-id: batch-id}
            (merge 
                (unwrap-panic batch-info)
                {quality-control-passed: passed})))))

;; Certificate of Analysis
(define-public (add-certificate-of-analysis
    (batch-id uint)
    (certificate-id uint)
    (test-results (string-ascii 500))
    (compliance-status (string-ascii 20))
    (expiry-date uint)
    (digital-signature (string-ascii 200)))
    (let
        ((batch-info (map-get? product-batches {batch-id: batch-id}))
         (product-info (map-get? products {product-id: (default-to u0 (get product-id batch-info))})))
        (asserts! (is-some batch-info) ERR_NOT_FOUND)
        (asserts! (is-some product-info) ERR_NOT_FOUND)
        (asserts! (is-eq (get manufacturer (unwrap-panic product-info)) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> expiry-date block-height) ERR_INVALID_PARAMS)
        (ok (map-set certificates-of-analysis
            {batch-id: batch-id, certificate-id: certificate-id}
            {
                issuer: tx-sender,
                issue-date: block-height,
                test-results: test-results,
                compliance-status: compliance-status,
                expiry-date: expiry-date,
                digital-signature: digital-signature
            }))))

;; Regulatory Compliance
(define-public (update-regulatory-compliance
    (product-id uint)
    (fda-approved bool)
    (gmp-certified bool)
    (iso-certified bool)
    (compliance-score uint)
    (risk-category (string-ascii 20)))
    (begin
        (asserts! (is-contract-owner) ERR_OWNER_ONLY)
        (asserts! (is-some (map-get? products {product-id: product-id})) ERR_NOT_FOUND)
        (asserts! (<= compliance-score u100) ERR_INVALID_PARAMS)
        (ok (map-set regulatory-compliance
            {product-id: product-id}
            {
                fda-approved: fda-approved,
                gmp-certified: gmp-certified,
                iso-certified: iso-certified,
                last-inspection: block-height,
                compliance-score: compliance-score,
                risk-category: risk-category
            }))))

;; Product Recall Management
(define-public (initiate-recall
    (product-id uint)
    (batch-ids (list 50 uint))
    (reason (string-ascii 200))
    (severity-level (string-ascii 20))
    (affected-units uint))
    (let
        ((recall-id (var-get next-batch-id))
         (product-info (map-get? products {product-id: product-id})))
        (asserts! (is-some product-info) ERR_NOT_FOUND)
        (asserts! (or (is-contract-owner) (is-eq (get manufacturer (unwrap-panic product-info)) tx-sender)) ERR_UNAUTHORIZED)
        (map-set product-recalls
            {recall-id: recall-id}
            {
                product-id: product-id,
                batch-ids: batch-ids,
                recall-date: block-height,
                reason: reason,
                severity-level: severity-level,
                status: "active",
                affected-units: affected-units
            })
        (map-set products
            {product-id: product-id}
            (merge 
                (unwrap-panic product-info)
                {approval-status: "recalled"}))
        (var-set next-batch-id (+ recall-id u1))
        (ok recall-id)))

;; Read-only functions
(define-read-only (get-product (product-id uint))
    (map-get? products {product-id: product-id}))

(define-read-only (get-batch (batch-id uint))
    (map-get? product-batches {batch-id: batch-id}))

(define-read-only (get-certificate (batch-id uint) (certificate-id uint))
    (map-get? certificates-of-analysis {batch-id: batch-id, certificate-id: certificate-id}))

(define-read-only (get-manufacturer (manufacturer principal))
    (map-get? authorized-manufacturers {manufacturer: manufacturer}))

(define-read-only (get-regulatory-compliance (product-id uint))
    (map-get? regulatory-compliance {product-id: product-id}))

(define-read-only (get-recall-info (recall-id uint))
    (map-get? product-recalls {recall-id: recall-id}))

(define-read-only (is-product-authentic (product-id uint) (batch-id uint))
    (let
        ((product-info (get-product product-id))
         (batch-info (get-batch batch-id)))
        (and 
            (is-some product-info)
            (is-some batch-info)
            (is-eq (get product-id (unwrap-panic batch-info)) product-id)
            (get quality-control-passed (unwrap-panic batch-info))
            (is-eq (get approval-status (unwrap-panic product-info)) "approved"))))

(define-read-only (is-batch-expired (batch-id uint))
    (let
        ((batch-info (get-batch batch-id)))
        (if (is-some batch-info)
            (>= block-height (get expiration-date (unwrap-panic batch-info)))
            true)))

(define-read-only (get-product-by-ndc (ndc-number (string-ascii 50)))
    (let
        ((product-id u1)) ;; This would require indexing in production
        (get-product product-id)))

(define-read-only (get-next-product-id)
    (var-get next-product-id))

(define-read-only (get-next-batch-id)
    (var-get next-batch-id))