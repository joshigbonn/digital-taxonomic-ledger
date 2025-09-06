;; Digital-Taxonomic-Archive-System
;; Distributed ledger framework for botanical specimen authentication and research collaboration
;; Implements immutable taxonomic records with cryptographic verification and multi-party access controls
;; Supports decentralized scientific workflows while ensuring specimen data provenance and integrity

;; ===============================
;; ERROR CODE DEFINITIONS
;; ===============================

;; System error responses for transaction validation
(define-constant ERR_INVALID_MORPHOMETRIC_DATA (err u704))
(define-constant ERR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERR_DUPLICATE_SPECIMEN_RECORD (err u702))
(define-constant ERR_INVALID_SPECIMEN_NAME (err u703))
(define-constant ERR_ACCESS_DENIED (err u705))
(define-constant ERR_UNAUTHORIZED_OPERATION (err u700))

;; Protocol administration and governance
(define-constant SYSTEM_ADMINISTRATOR tx-sender)

;; ===============================
;; GLOBAL STATE VARIABLES
;; ===============================

;; Sequential counter for specimen record identification
(define-data-var specimen-counter uint u0)

;; ===============================
;; PRIMARY DATA STORAGE STRUCTURES
;; ===============================

;; Core specimen data repository with taxonomic metadata
(define-map botanical-specimen-archive
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-owner: principal,
    measurement-data: uint,
    registration-block: uint,
    research-notes: (string-ascii 256),
    molecular-identifiers: (list 8 (string-ascii 40))
  }
)

;; Access control matrix for collaborative research permissions
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { can-access: bool }
)

;; ===============================
;; INTERNAL VALIDATION FUNCTIONS
;; ===============================

;; Validates molecular marker format compliance
(define-private (validate-molecular-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Checks individual molecular marker validity
(define-private (validate-single-marker (marker (string-ascii 40)))
  (and 
    (> (len marker) u0)
    (< (len marker) u41)
  )
)

;; Verifies specimen record existence in archive
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-archive { specimen-id: specimen-id }))
)

;; Confirms user ownership of specimen record
(define-private (verify-specimen-ownership (specimen-id uint) (user principal))
  (match (map-get? botanical-specimen-archive { specimen-id: specimen-id })
    specimen-info (is-eq (get specimen-owner specimen-info) user)
    false
  )
)

;; Retrieves morphometric measurement from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? botanical-specimen-archive { specimen-id: specimen-id })
    )
  )
)

;; ===============================
;; SPECIMEN MANAGEMENT FUNCTIONS
;; ===============================

;; Creates new specimen record with complete taxonomic metadata
(define-public (create-specimen-record (designation (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate specimen designation format
    (asserts! (> (len designation) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len designation) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate morphometric measurements
    (asserts! (> measurements u0) ERR_INVALID_MORPHOMETRIC_DATA)
    (asserts! (< measurements u2000000000) ERR_INVALID_MORPHOMETRIC_DATA)

    ;; Validate research notes format
    (asserts! (> (len notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate molecular marker data
    (asserts! (validate-molecular-markers markers) ERR_INVALID_SPECIMEN_NAME)

    ;; Store specimen data in archive
    (map-insert botanical-specimen-archive
      { specimen-id: new-specimen-id }
      {
        scientific-designation: designation,
        specimen-owner: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        research-notes: notes,
        molecular-identifiers: markers
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { can-access: true }
    )

    ;; Update specimen counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration function with reorganized validation
(define-public (register-botanical-sample (designation (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific designation validation checks
    (asserts! (> (len designation) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len designation) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Measurement data validation checks
    (asserts! (> measurements u0) ERR_INVALID_MORPHOMETRIC_DATA)
    (asserts! (< measurements u2000000000) ERR_INVALID_MORPHOMETRIC_DATA)

    ;; Research notes validation checks
    (asserts! (> (len notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Molecular identifiers validation
    (asserts! (validate-molecular-markers markers) ERR_INVALID_SPECIMEN_NAME)

    ;; Insert specimen into botanical archive
    (map-insert botanical-specimen-archive
      { specimen-id: new-specimen-id }
      {
        scientific-designation: designation,
        specimen-owner: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        research-notes: notes,
        molecular-identifiers: markers
      }
    )

    ;; Initialize researcher access permissions
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { can-access: true }
    )

    ;; Increment specimen identification counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Removes specimen record from the archive system
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists in archive
    (asserts! (specimen-record-exists specimen-id) ERR_SPECIMEN_NOT_FOUND)
    ;; Verify user has removal authorization
    (asserts! (is-eq (get specimen-owner specimen-info) tx-sender) ERR_ACCESS_DENIED)

    ;; Remove specimen from botanical archive
    (map-delete botanical-specimen-archive { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA MODIFICATION FUNCTIONS
;; ===============================

;; Updates existing specimen record with revised taxonomic data
(define-public (update-specimen-data (specimen-id uint) (new-designation (string-ascii 80)) (new-measurements uint) (new-notes (string-ascii 256)) (new-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-specimen (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has modification rights
    (asserts! (specimen-record-exists specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-owner current-specimen) tx-sender) ERR_ACCESS_DENIED)

    ;; Validate updated specimen designation
    (asserts! (> (len new-designation) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len new-designation) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate updated morphometric data
    (asserts! (> new-measurements u0) ERR_INVALID_MORPHOMETRIC_DATA)
    (asserts! (< new-measurements u2000000000) ERR_INVALID_MORPHOMETRIC_DATA)

    ;; Validate updated research notes
    (asserts! (> (len new-notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len new-notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate updated molecular markers
    (asserts! (validate-molecular-markers new-markers) ERR_INVALID_SPECIMEN_NAME)

    ;; Apply updates to specimen record
    (map-set botanical-specimen-archive
      { specimen-id: specimen-id }
      (merge current-specimen { 
        scientific-designation: new-designation, 
        measurement-data: new-measurements, 
        research-notes: new-notes, 
        molecular-identifiers: new-markers 
      })
    )
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL FUNCTIONS
;; ===============================

;; Retrieves complete specimen record for research purposes
(define-public (get-complete-specimen-data (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return comprehensive specimen information
    (ok {
      nomenclature: (get scientific-designation specimen-info),
      custodian: (get specimen-owner specimen-info),
      morphometry: (get measurement-data specimen-info),
      annotation: (get research-notes specimen-info),
      markers: (get molecular-identifiers specimen-info)
    })
  )
)

;; Generates specimen visualization data for interface display
(define-public (create-specimen-display (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Package specimen data for visualization system
    (ok {
      interface-section: "Herbarium Entry Visualization",
      herbarium-nomenclature: (get scientific-designation specimen-info),
      voucher-custodian: (get specimen-owner specimen-info),
      taxonomic-annotation: (get research-notes specimen-info),
      phylogenetic-markers: (get molecular-identifiers specimen-info)
    })
  )
)

;; Retrieves essential specimen information with minimal data transfer
(define-public (get-specimen-summary (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen identification data
    (ok {
      scientific-designation: (get scientific-designation specimen-info),
      specimen-owner: (get specimen-owner specimen-info),
      measurement-data: (get measurement-data specimen-info)
    })
  )
)

;; Extracts taxonomic research notes from specimen record
(define-public (get-specimen-notes (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-notes specimen-info))
  )
)

;; Returns minimal specimen identification for citation purposes
(define-public (get-specimen-citation (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready specimen information
    (ok {
      scientific-designation: (get scientific-designation specimen-info),
      specimen-owner: (get specimen-owner specimen-info)
    })
  )
)

;; ===============================
;; VALIDATION UTILITY FUNCTIONS
;; ===============================

;; Validates specimen registration parameters before submission
(define-public (verify-registration-parameters (designation (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (begin
    ;; Check scientific designation compliance
    (asserts! (> (len designation) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len designation) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Check morphometric measurement validity
    (asserts! (> measurements u0) ERR_INVALID_MORPHOMETRIC_DATA)
    (asserts! (< measurements u2000000000) ERR_INVALID_MORPHOMETRIC_DATA)

    ;; Check research notes format compliance
    (asserts! (> (len notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Check molecular marker data validity
    (asserts! (validate-molecular-markers markers) ERR_INVALID_SPECIMEN_NAME)
    (ok true)
  )
)

