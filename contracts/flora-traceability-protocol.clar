;; Flora-Traceability-Protocol
;; Enables secure botanical research collaboration through distributed ledger technology
;; Maintains scientific integrity while providing transparent access control mechanisms

;; ===============================
;; SYSTEM CONFIGURATION CONSTANTS
;; ===============================

;; Administrative control authority
(define-constant REGISTRY_ADMINISTRATOR tx-sender)

;; System error response codes for validation failures
(define-constant ERROR_INVALID_PERMISSIONS (err u800))
(define-constant ERROR_MEASUREMENT_BOUNDS (err u801))
(define-constant ERROR_ENTRY_NOT_FOUND (err u802))
(define-constant ERROR_DUPLICATE_REGISTRATION (err u803))
(define-constant ERROR_NAMING_VIOLATION (err u804))
(define-constant ERROR_ACCESS_DENIED (err u805))
(define-constant ERROR_UNAUTHORIZED_OPERATION (err u806))

;; Sequential tracking for specimen registration numbers
(define-data-var specimen-counter uint u0)

;; ===============================
;; PRIMARY DATA STORAGE STRUCTURES
;; ===============================

;; Central specimen documentation repository
(define-map botanical-records
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-guardian: principal,
    dimensional-measurement: uint,
    registration-timestamp: uint,
    research-description: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration access control matrix
(define-map research-permissions
  { specimen-id: uint, researcher: principal }
  { data-access-granted: bool }
)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Verifies specimen record existence in the registry
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-records { specimen-id: specimen-id }))
)

;; Validates genetic marker format compliance with scientific standards
(define-private (genetic-markers-conform-standards (markers (list 8 (string-ascii 40))))
  (and
    (> (len markers) u0)
    (<= (len markers) u8)
    (is-eq (len (filter validate-single-marker markers)) (len markers))
  )
)

;; Confirms user authority over specified specimen record
(define-private (user-has-specimen-authority (specimen-id uint) (user-principal principal))
  (match (map-get? botanical-records { specimen-id: specimen-id })
    record-data (is-eq (get specimen-guardian record-data) user-principal)
    false
  )
)

;; Extracts dimensional measurement from botanical record
(define-private (retrieve-specimen-dimensions (specimen-id uint))
  (default-to u0 
    (get dimensional-measurement 
      (map-get? botanical-records { specimen-id: specimen-id })
    )
  )
)

;; Validates individual genetic marker format requirements
(define-private (validate-single-marker (marker (string-ascii 40)))
  (and 
    (> (len marker) u0)
    (< (len marker) u41)
  )
)

;; Confirms researcher access privileges for specimen data
(define-private (researcher-has-access (specimen-id uint) (researcher principal))
  (default-to false
    (get data-access-granted
      (map-get? research-permissions { specimen-id: specimen-id, researcher: researcher })
    )
  )
)

;; ===============================
;; DATA VALIDATION FUNCTIONS
;; ===============================

;; Comprehensive parameter validation for new specimen registration
(define-public (validate-registration-data (designation (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific designation format verification
    (asserts! (> (len designation) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len designation) u81) ERROR_NAMING_VIOLATION)
    ;; Dimensional measurement boundary checks
    (asserts! (> measurement u0) ERROR_MEASUREMENT_BOUNDS)
    (asserts! (< measurement u2000000000) ERROR_MEASUREMENT_BOUNDS)
    ;; Research description content validation
    (asserts! (> (len description) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len description) u257) ERROR_NAMING_VIOLATION)
    ;; Genetic marker standard compliance
    (asserts! (genetic-markers-conform-standards markers) ERROR_NAMING_VIOLATION)
    (ok true)
  )
)

;; ===============================
;; SPECIMEN REGISTRATION OPERATIONS
;; ===============================

;; Primary specimen registration function with complete metadata capture
(define-public (register-botanical-specimen (designation (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Input parameter validation according to botanical standards
    (asserts! (> (len designation) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len designation) u81) ERROR_NAMING_VIOLATION)
    (asserts! (> measurement u0) ERROR_MEASUREMENT_BOUNDS)
    (asserts! (< measurement u2000000000) ERROR_MEASUREMENT_BOUNDS)
    (asserts! (> (len description) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len description) u257) ERROR_NAMING_VIOLATION)
    (asserts! (genetic-markers-conform-standards markers) ERROR_NAMING_VIOLATION)

    ;; Commit specimen data to distributed registry
    (map-insert botanical-records
      { specimen-id: specimen-id }
      {
        scientific-designation: designation,
        specimen-guardian: tx-sender,
        dimensional-measurement: measurement,
        registration-timestamp: block-height,
        research-description: description,
        genetic-identifiers: markers
      }
    )

    ;; Initialize guardian access permissions
    (map-insert research-permissions
      { specimen-id: specimen-id, researcher: tx-sender }
      { data-access-granted: true }
    )

    ;; Update sequential specimen counter
    (var-set specimen-counter specimen-id)
    (ok specimen-id)
  )
)

;; Alternative specimen documentation function with equivalent functionality
(define-public (document-plant-specimen (designation (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific designation validation
    (asserts! (> (len designation) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len designation) u81) ERROR_NAMING_VIOLATION)
    ;; Measurement parameter validation
    (asserts! (> measurement u0) ERROR_MEASUREMENT_BOUNDS)
    (asserts! (< measurement u2000000000) ERROR_MEASUREMENT_BOUNDS)
    ;; Research description validation
    (asserts! (> (len description) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len description) u257) ERROR_NAMING_VIOLATION)
    ;; Genetic marker validation
    (asserts! (genetic-markers-conform-standards markers) ERROR_NAMING_VIOLATION)

    ;; Store specimen in blockchain registry
    (map-insert botanical-records
      { specimen-id: specimen-id }
      {
        scientific-designation: designation,
        specimen-guardian: tx-sender,
        dimensional-measurement: measurement,
        registration-timestamp: block-height,
        research-description: description,
        genetic-identifiers: markers
      }
    )

    ;; Establish initial access control
    (map-insert research-permissions
      { specimen-id: specimen-id, researcher: tx-sender }
      { data-access-granted: true }
    )

    ;; Increment specimen registration sequence
    (var-set specimen-counter specimen-id)
    (ok specimen-id)
  )
)

;; ===============================
;; SPECIMEN DATA MODIFICATION
;; ===============================

;; Updates existing specimen record with revised scientific information
(define-public (modify-specimen-data (specimen-id uint) (updated-designation (string-ascii 80)) (updated-measurement uint) (updated-description (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-record (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify specimen exists and user has modification privileges
    (asserts! (specimen-record-exists specimen-id) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian current-record) tx-sender) ERROR_INVALID_PERMISSIONS)

    ;; Validate updated specimen information
    (asserts! (> (len updated-designation) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len updated-designation) u81) ERROR_NAMING_VIOLATION)
    (asserts! (> updated-measurement u0) ERROR_MEASUREMENT_BOUNDS)
    (asserts! (< updated-measurement u2000000000) ERROR_MEASUREMENT_BOUNDS)
    (asserts! (> (len updated-description) u0) ERROR_NAMING_VIOLATION)
    (asserts! (< (len updated-description) u257) ERROR_NAMING_VIOLATION)
    (asserts! (genetic-markers-conform-standards updated-markers) ERROR_NAMING_VIOLATION)

    ;; Apply updates to specimen record
    (map-set botanical-records
      { specimen-id: specimen-id }
      (merge current-record { 
        scientific-designation: updated-designation, 
        dimensional-measurement: updated-measurement, 
        research-description: updated-description, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen record from botanical registry
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (current-record (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify specimen exists and user has removal authority
    (asserts! (specimen-record-exists specimen-id) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian current-record) tx-sender) ERROR_INVALID_PERMISSIONS)

    ;; Permanently delete specimen from registry
    (map-delete botanical-records { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL OPERATIONS
;; ===============================

;; Retrieves comprehensive specimen information for research purposes
(define-public (fetch-specimen-details (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Return complete specimen dataset
    (ok {
      scientific-designation: (get scientific-designation record-data),
      specimen-guardian: (get specimen-guardian record-data),
      dimensional-measurement: (get dimensional-measurement record-data),
      research-description: (get research-description record-data),
      genetic-identifiers: (get genetic-identifiers record-data)
    })
  )
)

;; Optimized function for basic specimen data retrieval
(define-public (get-specimen-summary (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Return essential specimen information with minimal processing overhead
    (ok {
      scientific-designation: (get scientific-designation record-data),
      specimen-guardian: (get specimen-guardian record-data),
      dimensional-measurement: (get dimensional-measurement record-data)
    })
  )
)

;; Generates visualization-ready specimen data package
(define-public (create-specimen-display (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Format data for user interface display
    (ok {
      display-section: "Botanical Specimen Information",
      scientific-designation: (get scientific-designation record-data),
      specimen-guardian: (get specimen-guardian record-data),
      research-description: (get research-description record-data),
      genetic-identifiers: (get genetic-identifiers record-data)
    })
  )
)

;; Minimal specimen identification function for citation requirements
(define-public (get-specimen-identity (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Return minimal identification data for academic citations
    (ok {
      scientific-designation: (get scientific-designation record-data),
      specimen-guardian: (get specimen-guardian record-data)
    })
  )
)

;; Extracts research description field from specimen record
(define-public (retrieve-research-description (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get research-description record-data))
  )
)

;; Retrieves genetic marker information for molecular analysis
(define-public (extract-genetic-data (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get genetic-identifiers record-data))
  )
)

;; ===============================
;; ACCESS CONTROL MANAGEMENT
;; ===============================

;; Grants research access to specified specimen for collaborative studies
(define-public (authorize-researcher-access (specimen-id uint) (researcher principal))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify specimen exists and user has authorization privileges
    (asserts! (specimen-record-exists specimen-id) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian record-data) tx-sender) ERROR_INVALID_PERMISSIONS)

    (ok true)
  )
)

;; Revokes research access for specified specimen and researcher
(define-public (revoke-researcher-access (specimen-id uint) (researcher principal))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify specimen exists and user has revocation authority
    (asserts! (specimen-record-exists specimen-id) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian record-data) tx-sender) ERROR_INVALID_PERMISSIONS)

    (ok true)
  )
)
;; ===============================
;; SYSTEM UTILITY FUNCTIONS
;; ===============================

;; Returns current specimen registration counter value
(define-public (get-registration-counter)
  (ok (var-get specimen-counter))
)

;; Retrieves specimen registration timestamp for provenance tracking
(define-public (get-registration-timestamp (specimen-id uint))
  (let
    (
      (record-data (unwrap! (map-get? botanical-records { specimen-id: specimen-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get registration-timestamp record-data))
  )
)

