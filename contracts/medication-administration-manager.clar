;; Medication Administration Manager
;; Comprehensive smart contract for tracking medication schedules, verifying physician orders,
;; documenting administration, monitoring resident health, and ensuring compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-expired-order (err u103))
(define-constant err-already-administered (err u104))

;; Data Variables
(define-data-var resident-id-nonce uint u0)
(define-data-var order-id-nonce uint u0)
(define-data-var administration-id-nonce uint u0)

;; Data Maps

;; Assisted living facilities registry
(define-map facilities
    { facility-id: principal }
    {
        name: (string-ascii 100),
        location: (string-ascii 150),
        license-number: (string-ascii 50),
        is-authorized: bool,
        residents-count: uint
    }
)

;; Residents
(define-map residents
    { resident-id: uint }
    {
        facility: principal,
        name: (string-ascii 100),
        date-of-birth: uint,
        admission-date: uint,
        allergies: (list 10 (string-ascii 50)),
        medical-conditions: (list 10 (string-ascii 100)),
        emergency-contact: (string-ascii 150)
    }
)

;; Physician orders
(define-map physician-orders
    { order-id: uint }
    {
        resident-id: uint,
        physician: principal,
        medication-name: (string-ascii 100),
        dosage: (string-ascii 50),
        frequency: (string-ascii 50),
        route: (string-ascii 50),
        start-date: uint,
        end-date: (optional uint),
        special-instructions: (string-ascii 200),
        is-active: bool
    }
)

;; Medication administration records
(define-map administrations
    { administration-id: uint }
    {
        order-id: uint,
        resident-id: uint,
        administered-by: principal,
        administration-time: uint,
        dosage-given: (string-ascii 50),
        notes: (string-ascii 200),
        confirmed: bool
    }
)

;; Staff registry (nurses, caregivers)
(define-map staff
    { staff-id: principal }
    {
        facility: principal,
        name: (string-ascii 100),
        role: (string-ascii 50),
        license-number: (string-ascii 50),
        is-authorized: bool
    }
)

;; Physicians registry
(define-map physicians
    { physician-id: principal }
    {
        name: (string-ascii 100),
        medical-license: (string-ascii 50),
        specialization: (string-ascii 100),
        is-authorized: bool
    }
)

;; Health monitoring records
(define-map health-vitals
    { resident-id: uint, record-number: uint }
    {
        recorded-by: principal,
        record-time: uint,
        blood-pressure-systolic: uint,
        blood-pressure-diastolic: uint,
        heart-rate: uint,
        temperature: uint,
        oxygen-saturation: uint,
        notes: (string-ascii 200)
    }
)

;; Health record counter
(define-map resident-health-record-count
    { resident-id: uint }
    { count: uint }
)

;; Medication schedule tracking
(define-map medication-schedules
    { resident-id: uint, schedule-id: uint }
    {
        order-id: uint,
        scheduled-times: (list 10 uint),
        last-administered: (optional uint),
        next-due: uint,
        is-active: bool
    }
)

;; Compliance tracking
(define-map compliance-reports
    { facility: principal, report-id: uint }
    {
        report-date: uint,
        medications-due: uint,
        medications-administered: uint,
        missed-doses: uint,
        compliance-rate: uint
    }
)

;; Read-only functions

(define-read-only (get-facility (facility principal))
    (map-get? facilities { facility-id: facility })
)

(define-read-only (get-resident (id uint))
    (map-get? residents { resident-id: id })
)

(define-read-only (get-physician-order (id uint))
    (map-get? physician-orders { order-id: id })
)

(define-read-only (get-administration (id uint))
    (map-get? administrations { administration-id: id })
)

(define-read-only (get-staff (staff-member principal))
    (map-get? staff { staff-id: staff-member })
)

(define-read-only (get-physician (physician principal))
    (map-get? physicians { physician-id: physician })
)

(define-read-only (is-facility-authorized (facility principal))
    (match (get-facility facility)
        facility-data (get is-authorized facility-data)
        false
    )
)

(define-read-only (is-staff-authorized (staff-member principal))
    (match (get-staff staff-member)
        staff-data (get is-authorized staff-data)
        false
    )
)

(define-read-only (is-physician-authorized (physician principal))
    (match (get-physician physician)
        physician-data (get is-authorized physician-data)
        false
    )
)

;; Public functions

;; Register facility
(define-public (register-facility
    (facility principal)
    (name (string-ascii 100))
    (location (string-ascii 150))
    (license (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set facilities
            { facility-id: facility }
            {
                name: name,
                location: location,
                license-number: license,
                is-authorized: true,
                residents-count: u0
            }
        ))
    )
)

;; Register physician
(define-public (register-physician
    (physician principal)
    (name (string-ascii 100))
    (license (string-ascii 50))
    (spec (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set physicians
            { physician-id: physician }
            {
                name: name,
                medical-license: license,
                specialization: spec,
                is-authorized: true
            }
        ))
    )
)

;; Register staff
(define-public (register-staff-member
    (staff-member principal)
    (facility principal)
    (name (string-ascii 100))
    (role (string-ascii 50))
    (license (string-ascii 50)))
    (begin
        (asserts! (is-facility-authorized facility) err-unauthorized)
        (asserts! (is-eq tx-sender facility) err-unauthorized)
        (ok (map-set staff
            { staff-id: staff-member }
            {
                facility: facility,
                name: name,
                role: role,
                license-number: license,
                is-authorized: true
            }
        ))
    )
)

;; Admit resident
(define-public (admit-resident
    (name (string-ascii 100))
    (dob uint)
    (allergies (list 10 (string-ascii 50)))
    (conditions (list 10 (string-ascii 100)))
    (emergency (string-ascii 150)))
    (let
        (
            (resident-id (+ (var-get resident-id-nonce) u1))
        )
        (asserts! (is-facility-authorized tx-sender) err-unauthorized)
        
        (map-set residents
            { resident-id: resident-id }
            {
                facility: tx-sender,
                name: name,
                date-of-birth: dob,
                admission-date: stacks-block-height,
                allergies: allergies,
                medical-conditions: conditions,
                emergency-contact: emergency
            }
        )
        
        (match (get-facility tx-sender)
            facility-data
            (map-set facilities
                { facility-id: tx-sender }
                (merge facility-data {
                    residents-count: (+ (get residents-count facility-data) u1)
                })
            )
            false
        )
        
        (var-set resident-id-nonce resident-id)
        (ok resident-id)
    )
)

;; Create physician order
(define-public (create-physician-order
    (resident-id uint)
    (medication (string-ascii 100))
    (dosage (string-ascii 50))
    (frequency (string-ascii 50))
    (route (string-ascii 50))
    (duration-blocks uint)
    (instructions (string-ascii 200)))
    (let
        (
            (order-id (+ (var-get order-id-nonce) u1))
            (current-block stacks-block-height)
        )
        (asserts! (is-physician-authorized tx-sender) err-unauthorized)
        (asserts! (is-some (get-resident resident-id)) err-not-found)
        
        (map-set physician-orders
            { order-id: order-id }
            {
                resident-id: resident-id,
                physician: tx-sender,
                medication-name: medication,
                dosage: dosage,
                frequency: frequency,
                route: route,
                start-date: current-block,
                end-date: (some (+ current-block duration-blocks)),
                special-instructions: instructions,
                is-active: true
            }
        )
        
        (var-set order-id-nonce order-id)
        (ok order-id)
    )
)

;; Record medication administration
(define-public (record-administration
    (order-id uint)
    (dosage-given (string-ascii 50))
    (notes (string-ascii 200)))
    (let
        (
            (administration-id (+ (var-get administration-id-nonce) u1))
        )
        (asserts! (is-staff-authorized tx-sender) err-unauthorized)
        
        (match (get-physician-order order-id)
            order-data
            (begin
                (asserts! (get is-active order-data) err-expired-order)
                
                (map-set administrations
                    { administration-id: administration-id }
                    {
                        order-id: order-id,
                        resident-id: (get resident-id order-data),
                        administered-by: tx-sender,
                        administration-time: stacks-block-height,
                        dosage-given: dosage-given,
                        notes: notes,
                        confirmed: true
                    }
                )
                
                (var-set administration-id-nonce administration-id)
                (ok administration-id)
            )
            err-not-found
        )
    )
)

;; Record health vitals
(define-public (record-vitals
    (resident-id uint)
    (bp-sys uint)
    (bp-dia uint)
    (hr uint)
    (temp uint)
    (o2-sat uint)
    (notes (string-ascii 200)))
    (let
        (
            (current-count (default-to u0 
                (get count (map-get? resident-health-record-count { resident-id: resident-id }))))
            (new-count (+ current-count u1))
        )
        (asserts! (is-staff-authorized tx-sender) err-unauthorized)
        (asserts! (is-some (get-resident resident-id)) err-not-found)
        
        (map-set health-vitals
            { resident-id: resident-id, record-number: new-count }
            {
                recorded-by: tx-sender,
                record-time: stacks-block-height,
                blood-pressure-systolic: bp-sys,
                blood-pressure-diastolic: bp-dia,
                heart-rate: hr,
                temperature: temp,
                oxygen-saturation: o2-sat,
                notes: notes
            }
        )
        
        (map-set resident-health-record-count
            { resident-id: resident-id }
            { count: new-count }
        )
        
        (ok new-count)
    )
)

;; Discontinue physician order
(define-public (discontinue-order (order-id uint))
    (begin
        (asserts! (is-physician-authorized tx-sender) err-unauthorized)
        
        (match (get-physician-order order-id)
            order-data
            (begin
                (asserts! (is-eq (get physician order-data) tx-sender) err-unauthorized)
                (ok (map-set physician-orders
                    { order-id: order-id }
                    (merge order-data { is-active: false })
                ))
            )
            err-not-found
        )
    )
)
