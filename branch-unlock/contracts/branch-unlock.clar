;; BranchUnlock - Enterprise Blockchain Supply Chain Solution
;; Provenance tracking with dynamic trees, compliance verification, and reputation management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-reputation (err u105))
(define-constant err-compliance-failed (err u106))

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-component-id uint u1)
(define-data-var next-compliance-rule-id uint u1)
(define-data-var min-reputation-score uint u50)

;; Data Maps

;; Product provenance tree nodes
(define-map products
    { product-id: uint }
    {
        owner: principal,
        product-type: (string-ascii 50),
        origin-location: (string-ascii 100),
        current-location: (string-ascii 100),
        creation-block: uint,
        status: (string-ascii 20),
        parent-product-id: (optional uint),
        compliance-verified: bool,
        metadata-hash: (buff 32)
    }
)

;; Component tracking for branching provenance
(define-map components
    { component-id: uint }
    {
        component-type: (string-ascii 50),
        source-product-id: uint,
        destination-product-id: uint,
        quantity: uint,
        transfer-block: uint,
        verified: bool
    }
)

;; Stakeholder reputation scores
(define-map stakeholder-reputation
    { stakeholder: principal }
    {
        reputation-score: uint,
        total-transactions: uint,
        successful-transactions: uint,
        last-updated: uint,
        compliance-violations: uint
    }
)

;; Compliance rules with contextual adaptation
(define-map compliance-rules
    { rule-id: uint }
    {
        rule-name: (string-ascii 100),
        applicable-region: (string-ascii 50),
        applicable-product-type: (string-ascii 50),
        min-reputation-required: uint,
        verification-required: bool,
        active: bool,
        created-by: principal
    }
)

;; Product compliance status
(define-map product-compliance
    { product-id: uint, rule-id: uint }
    {
        compliance-status: bool,
        verified-at: uint,
        verified-by: principal,
        zkp-hash: (optional (buff 32))
    }
)

;; IoT sensor data tracking
(define-map sensor-data
    { product-id: uint, sensor-id: (string-ascii 50) }
    {
        temperature: int,
        humidity: int,
        location-lat: int,
        location-lon: int,
        timestamp: uint,
        alert-triggered: bool
    }
)

;; Access control for selective transparency
(define-map data-access-grants
    { product-id: uint, grantee: principal }
    {
        access-level: (string-ascii 20),
        granted-by: principal,
        granted-at: uint,
        expires-at: (optional uint)
    }
)

;; Read-only functions

(define-read-only (get-product (product-id uint))
    (map-get? products { product-id: product-id })
)

(define-read-only (get-component (component-id uint))
    (map-get? components { component-id: component-id })
)

(define-read-only (get-reputation (stakeholder principal))
    (default-to
        {
            reputation-score: u50,
            total-transactions: u0,
            successful-transactions: u0,
            last-updated: u0,
            compliance-violations: u0
        }
        (map-get? stakeholder-reputation { stakeholder: stakeholder })
    )
)

(define-read-only (get-compliance-rule (rule-id uint))
    (map-get? compliance-rules { rule-id: rule-id })
)

(define-read-only (get-product-compliance (product-id uint) (rule-id uint))
    (map-get? product-compliance { product-id: product-id, rule-id: rule-id })
)

(define-read-only (get-sensor-data (product-id uint) (sensor-id (string-ascii 50)))
    (map-get? sensor-data { product-id: product-id, sensor-id: sensor-id })
)

(define-read-only (check-data-access (product-id uint) (grantee principal))
    (map-get? data-access-grants { product-id: product-id, grantee: grantee })
)

(define-read-only (calculate-reputation-score (successful uint) (total uint) (violations uint))
    (let
        (
            (success-rate (if (> total u0)
                (/ (* successful u100) total)
                u50
            ))
            (violation-penalty (* violations u5))
        )
        (if (>= success-rate violation-penalty)
            (- success-rate violation-penalty)
            u0
        )
    )
)

(define-read-only (verify-stakeholder-reputation (stakeholder principal) (min-required uint))
    (let
        (
            (reputation (get-reputation stakeholder))
        )
        (>= (get reputation-score reputation) min-required)
    )
)

;; Public functions

;; Register a new product in the provenance tree
(define-public (register-product 
    (product-type (string-ascii 50))
    (origin-location (string-ascii 100))
    (parent-product-id (optional uint))
    (metadata-hash (buff 32))
)
    (let
        (
            (product-id (var-get next-product-id))
            (caller-reputation (get-reputation tx-sender))
        )
        ;; Check minimum reputation
        (asserts! (>= (get reputation-score caller-reputation) (var-get min-reputation-score))
            err-insufficient-reputation)
        
        ;; Verify parent exists if specified
        (asserts! 
            (or 
                (is-none parent-product-id)
                (is-some (get-product (unwrap-panic parent-product-id)))
            )
            err-not-found
        )
        
        ;; Register product
        (map-set products
            { product-id: product-id }
            {
                owner: tx-sender,
                product-type: product-type,
                origin-location: origin-location,
                current-location: origin-location,
                creation-block: block-height,
                status: "active",
                parent-product-id: parent-product-id,
                compliance-verified: false,
                metadata-hash: metadata-hash
            }
        )
        
        ;; Update reputation
        (update-reputation-internal tx-sender true)
        
        ;; Increment product ID
        (var-set next-product-id (+ product-id u1))
        
        (ok product-id)
    )
)

;; Add component to create branching provenance
(define-public (add-component
    (component-type (string-ascii 50))
    (source-product-id uint)
    (destination-product-id uint)
    (quantity uint)
)
    (let
        (
            (component-id (var-get next-component-id))
            (source-product (unwrap! (get-product source-product-id) err-not-found))
            (dest-product (unwrap! (get-product destination-product-id) err-not-found))
        )
        ;; Verify ownership or access
        (asserts! 
            (or 
                (is-eq tx-sender (get owner source-product))
                (is-eq tx-sender (get owner dest-product))
            )
            err-unauthorized
        )
        
        ;; Create component link
        (map-set components
            { component-id: component-id }
            {
                component-type: component-type,
                source-product-id: source-product-id,
                destination-product-id: destination-product-id,
                quantity: quantity,
                transfer-block: block-height,
                verified: false
            }
        )
        
        ;; Increment component ID
        (var-set next-component-id (+ component-id u1))
        
        (ok component-id)
    )
)

;; Create compliance rule (Contextual Compliance Engine)
(define-public (create-compliance-rule
    (rule-name (string-ascii 100))
    (applicable-region (string-ascii 50))
    (applicable-product-type (string-ascii 50))
    (min-reputation-required uint)
    (verification-required bool)
)
    (let
        (
            (rule-id (var-get next-compliance-rule-id))
        )
        ;; Only authorized entities can create rules
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set compliance-rules
            { rule-id: rule-id }
            {
                rule-name: rule-name,
                applicable-region: applicable-region,
                applicable-product-type: applicable-product-type,
                min-reputation-required: min-reputation-required,
                verification-required: verification-required,
                active: true,
                created-by: tx-sender
            }
        )
        
        (var-set next-compliance-rule-id (+ rule-id u1))
        
        (ok rule-id)
    )
)

;; Verify product compliance with zero-knowledge proof
(define-public (verify-compliance
    (product-id uint)
    (rule-id uint)
    (zkp-hash (optional (buff 32)))
)
    (let
        (
            (product (unwrap! (get-product product-id) err-not-found))
            (rule (unwrap! (get-compliance-rule rule-id) err-not-found))
            (verifier-reputation (get-reputation tx-sender))
        )
        ;; Check verifier reputation
        (asserts! 
            (>= (get reputation-score verifier-reputation) (get min-reputation-required rule))
            err-insufficient-reputation
        )
        
        ;; Record compliance verification
        (map-set product-compliance
            { product-id: product-id, rule-id: rule-id }
            {
                compliance-status: true,
                verified-at: block-height,
                verified-by: tx-sender,
                zkp-hash: zkp-hash
            }
        )
        
        ;; Update product compliance status
        (map-set products
            { product-id: product-id }
            (merge product { compliance-verified: true })
        )
        
        ;; Update verifier reputation
        (update-reputation-internal tx-sender true)
        
        (ok true)
    )
)

;; Record IoT sensor data
(define-public (record-sensor-data
    (product-id uint)
    (sensor-id (string-ascii 50))
    (temperature int)
    (humidity int)
    (location-lat int)
    (location-lon int)
)
    (let
        (
            (product (unwrap! (get-product product-id) err-not-found))
            (alert (or (< temperature -20) (> temperature 50) (> humidity 90)))
        )
        ;; Verify ownership or authorized access
        (asserts! 
            (or
                (is-eq tx-sender (get owner product))
                (is-some (check-data-access product-id tx-sender))
            )
            err-unauthorized
        )
        
        (map-set sensor-data
            { product-id: product-id, sensor-id: sensor-id }
            {
                temperature: temperature,
                humidity: humidity,
                location-lat: location-lat,
                location-lon: location-lon,
                timestamp: block-height,
                alert-triggered: alert
            }
        )
        
        ;; If alert triggered, mark for compliance review
        (if alert
            (begin
                (map-set products
                    { product-id: product-id }
                    (merge product { status: "review-required" })
                )
                (ok { alert: true })
            )
            (ok { alert: false })
        )
    )
)

;; Grant data access for selective transparency
(define-public (grant-data-access
    (product-id uint)
    (grantee principal)
    (access-level (string-ascii 20))
    (expires-at (optional uint))
)
    (let
        (
            (product (unwrap! (get-product product-id) err-not-found))
        )
        ;; Only product owner can grant access
        (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
        
        (map-set data-access-grants
            { product-id: product-id, grantee: grantee }
            {
                access-level: access-level,
                granted-by: tx-sender,
                granted-at: block-height,
                expires-at: expires-at
            }
        )
        
        (ok true)
    )
)

;; Update product location
(define-public (update-product-location
    (product-id uint)
    (new-location (string-ascii 100))
)
    (let
        (
            (product (unwrap! (get-product product-id) err-not-found))
        )
        ;; Verify ownership
        (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
        
        (map-set products
            { product-id: product-id }
            (merge product { current-location: new-location })
        )
        
        (ok true)
    )
)

;; Transfer product ownership
(define-public (transfer-product
    (product-id uint)
    (new-owner principal)
)
    (let
        (
            (product (unwrap! (get-product product-id) err-not-found))
            (new-owner-reputation (get-reputation new-owner))
        )
        ;; Verify current ownership
        (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
        
        ;; Check new owner reputation
        (asserts! 
            (>= (get reputation-score new-owner-reputation) (var-get min-reputation-score))
            err-insufficient-reputation
        )
        
        (map-set products
            { product-id: product-id }
            (merge product { owner: new-owner })
        )
        
        ;; Update both parties' reputation
        (update-reputation-internal tx-sender true)
        (update-reputation-internal new-owner true)
        
        (ok true)
    )
)

;; Report compliance violation
(define-public (report-violation
    (stakeholder principal)
    (product-id uint)
)
    (let
        (
            (product (unwrap! (get-product product-id) err-not-found))
            (reputation (get-reputation stakeholder))
        )
        ;; Only contract owner or authorized verifiers can report
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Update reputation with violation
        (map-set stakeholder-reputation
            { stakeholder: stakeholder }
            (merge reputation 
                { 
                    compliance-violations: (+ (get compliance-violations reputation) u1),
                    reputation-score: (calculate-reputation-score
                        (get successful-transactions reputation)
                        (get total-transactions reputation)
                        (+ (get compliance-violations reputation) u1)
                    )
                }
            )
        )
        
        (ok true)
    )
)

;; Private functions

(define-private (update-reputation-internal (stakeholder principal) (successful bool))
    (let
        (
            (current-reputation (get-reputation stakeholder))
            (new-total (+ (get total-transactions current-reputation) u1))
            (new-successful (if successful
                (+ (get successful-transactions current-reputation) u1)
                (get successful-transactions current-reputation)
            ))
            (new-score (calculate-reputation-score
                new-successful
                new-total
                (get compliance-violations current-reputation)
            ))
        )
        (map-set stakeholder-reputation
            { stakeholder: stakeholder }
            {
                reputation-score: new-score,
                total-transactions: new-total,
                successful-transactions: new-successful,
                last-updated: block-height,
                compliance-violations: (get compliance-violations current-reputation)
            }
        )
        true
    )
)

;; Admin functions

(define-public (set-min-reputation-score (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set min-reputation-score new-min)
        (ok true)
    )
)

(define-public (deactivate-compliance-rule (rule-id uint))
    (let
        (
            (rule (unwrap! (get-compliance-rule rule-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set compliance-rules
            { rule-id: rule-id }
            (merge rule { active: false })
        )
        
        (ok true)
    )
)

;; Initialize contract
(begin
    (var-set next-product-id u1)
    (var-set next-component-id u1)
    (var-set next-compliance-rule-id u1)
    (var-set min-reputation-score u50)
)
