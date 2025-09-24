;; MedChain - Medical Record Verification System
;; Version: 1.0.0
;; Manage patient medical records with healthcare provider validation

(define-map medical-records uint {
  provider: principal,
  patient-identifier: (string-utf8 64),
  treatment-summary: (string-utf8 256),
  treatment-date: uint,
  clinic-location: (string-utf8 64),
  record-validated: bool
})

(define-map provider-records principal (list 100 uint))
(define-map licensed-providers principal bool)
(define-data-var record-id-tracker uint u0)

;; Error codes
(define-constant err-not-provider (err u800))
(define-constant err-not-validator (err u801))
(define-constant err-record-not-found (err u802))
(define-constant err-unauthorized-access (err u803))
(define-constant err-record-limit-exceeded (err u804))
(define-constant err-invalid-provider-address (err u805))
(define-constant err-invalid-patient-id (err u806))
(define-constant err-invalid-treatment-summary (err u807))
(define-constant err-invalid-treatment-date (err u808))
(define-constant err-invalid-clinic-name (err u809))
(define-constant err-invalid-record-id (err u810))

;; Medical board administrator for provider licensing
(define-constant medical-board-admin tx-sender)

;; Register licensed healthcare provider
(define-public (register-licensed-provider (provider principal))
  (begin
    ;; Check if sender is medical board administrator
    (asserts! (is-eq tx-sender medical-board-admin) err-unauthorized-access)
    
    ;; Validate provider principal
    (asserts! (not (is-eq provider 'SP000000000000000000002Q6VF78)) err-invalid-provider-address)
    
    ;; Add provider to registry
    (ok (map-set licensed-providers provider true))
  ))

;; Store patient medical record
(define-public (store-medical-record
  (patient-identifier (string-utf8 64))
  (treatment-summary (string-utf8 256))
  (treatment-date uint)
  (clinic-location (string-utf8 64)))
  (let
    ((record-id (var-get record-id-tracker))
     (provider tx-sender)
     (current-records (default-to (list) (map-get? provider-records provider))))
    
    ;; Validate inputs
    (asserts! (> (len patient-identifier) u0) err-invalid-patient-id)
    (asserts! (> (len treatment-summary) u0) err-invalid-treatment-summary)
    (asserts! (> treatment-date u0) err-invalid-treatment-date)
    (asserts! (> (len clinic-location) u0) err-invalid-clinic-name)
    
    ;; Check record limit
    (asserts! (< (len current-records) u100) err-record-limit-exceeded)
    
    ;; Store medical record information
    (map-set medical-records record-id {
      provider: provider,
      patient-identifier: patient-identifier,
      treatment-summary: treatment-summary,
      treatment-date: treatment-date,
      clinic-location: clinic-location,
      record-validated: false
    })
    
    ;; Update provider records
    (let
      ((updated-records (unwrap-panic (as-max-len? (concat (list record-id) current-records) u100))))
      (map-set provider-records provider updated-records)
    )
    
    ;; Increment record ID tracker
    (var-set record-id-tracker (+ record-id u1))
    
    (ok record-id)))

;; Validate medical record
(define-public (validate-medical-record (record-id uint))
  (begin
    ;; Validate record ID
    (asserts! (< record-id (var-get record-id-tracker)) err-invalid-record-id)
    
    (let
      ((record (unwrap! (map-get? medical-records record-id) err-record-not-found)))
      
      ;; Check if sender is licensed provider
      (asserts! (default-to false (map-get? licensed-providers tx-sender)) err-not-validator)
      
      ;; Update record validation status
      (ok (map-set medical-records record-id (merge record {record-validated: true})))
    )
  ))

;; Get medical record details
(define-read-only (get-medical-record (record-id uint))
  (map-get? medical-records record-id))

;; Get provider records
(define-read-only (get-provider-records (provider principal))
  (default-to (list) (map-get? provider-records provider)))

;; Check licensed provider status
(define-read-only (is-licensed-provider (address principal))
  (default-to false (map-get? licensed-providers address)))

;; Get total records
(define-read-only (get-total-records)
  (var-get record-id-tracker))

;; Get system stats
(define-read-only (get-system-stats)
  {
    admin: medical-board-admin,
    total-records: (var-get record-id-tracker)
  })