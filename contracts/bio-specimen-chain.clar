;; BioSpecimen-Tracking-Engine
;; Decentralized specimen verification system enabling secure botanical research collaboration
;; Implements immutable plant collection records with granular permission controls
;; Supports taxonomic data integrity through blockchain-based authentication mechanisms

;; ===============================
;; ERROR DEFINITIONS AND CONSTANTS  
;; ===============================

(define-constant ERR_SPECIMEN_NOT_FOUND (err u401))
(define-constant ERR_ACCESS_DENIED (err u402)) 
(define-constant ERR_INVALID_SPECIMEN_NAME (err u403))
(define-constant ERR_DUPLICATE_RECORD (err u404))
(define-constant ERR_INVALID_MEASUREMENTS (err u405))
(define-constant ERR_PERMISSION_DENIED (err u406))
(define-constant CONTRACT_DEPLOYER tx-sender)

;; ===============================
;; STATE VARIABLES
;; ===============================

(define-data-var specimen-counter uint u0)

;; ===============================  
;; DATA STRUCTURES
;; ===============================

;; Core botanical specimen registry mapping
(define-map botanical-specimen-vault
  { specimen-id: uint }
  {
    scientific-name: (string-ascii 80),
    collection-curator: principal,
    specimen-dimensions: uint,
    registration-block: uint,
    research-notes: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research access control matrix
(define-map research-access-permissions  
  { specimen-id: uint, researcher: principal }
  { has-view-access: bool }
)

;; ===============================
;; PRIVATE HELPER FUNCTIONS
;; ===============================

;; Validates genetic marker format compliance
(define-private (validate-genetic-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Checks individual genetic marker validity  
(define-private (validate-single-marker (genetic-marker (string-ascii 40)))
  (and 
    (> (len genetic-marker) u0)
    (< (len genetic-marker) u41)
  )
)

;; Verifies specimen record exists in vault
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-vault { specimen-id: specimen-id }))
)

;; Confirms curator ownership of specimen record
(define-private (verify-curator-ownership (specimen-id uint) (curator-principal principal))
  (match (map-get? botanical-specimen-vault { specimen-id: specimen-id })
    specimen-record (is-eq (get collection-curator specimen-record) curator-principal)
    false
  )
)

;; Retrieves specimen measurement data
(define-private (get-specimen-measurements (specimen-id uint))
  (default-to u0 
    (get specimen-dimensions 
      (map-get? botanical-specimen-vault { specimen-id: specimen-id })
    )
  )
)

;; ===============================
;; PUBLIC REGISTRATION FUNCTIONS
;; ===============================

;; Primary specimen registration interface
(define-public (register-botanical-specimen (scientific-name (string-ascii 80)) (dimensions uint) (notes (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate scientific nomenclature standards
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate morphological measurements
    (asserts! (> dimensions u0) ERR_INVALID_MEASUREMENTS)
    (asserts! (< dimensions u2000000000) ERR_INVALID_MEASUREMENTS)

    ;; Validate research documentation
    (asserts! (> (len notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate genetic marker data
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SPECIMEN_NAME)

    ;; Register specimen in botanical vault
    (map-insert botanical-specimen-vault
      { specimen-id: new-specimen-id }
      {
        scientific-name: scientific-name,
        collection-curator: tx-sender,
        specimen-dimensions: dimensions,
        registration-block: block-height,
        research-notes: notes,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Grant initial access permissions to curator
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { has-view-access: true }
    )

    ;; Update specimen counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen cataloging method
(define-public (catalog-plant-specimen (scientific-name (string-ascii 80)) (dimensions uint) (notes (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (next-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific name validation
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Dimensional data validation
    (asserts! (> dimensions u0) ERR_INVALID_MEASUREMENTS)
    (asserts! (< dimensions u2000000000) ERR_INVALID_MEASUREMENTS)

    ;; Research notes validation  
    (asserts! (> (len notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Genetic data validation
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SPECIMEN_NAME)

    ;; Store specimen in decentralized vault
    (map-insert botanical-specimen-vault
      { specimen-id: next-specimen-id }
      {
        scientific-name: scientific-name,
        collection-curator: tx-sender,
        specimen-dimensions: dimensions,
        registration-block: block-height,
        research-notes: notes,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Initialize curator permissions
    (map-insert research-access-permissions
      { specimen-id: next-specimen-id, researcher: tx-sender }
      { has-view-access: true }
    )

    ;; Increment specimen tracking counter
    (var-set specimen-counter next-specimen-id)
    (ok next-specimen-id)
  )
)

;; ===============================
;; DATA MODIFICATION FUNCTIONS  
;; ===============================

;; Updates existing specimen records with new taxonomic data
(define-public (modify-specimen-record (specimen-id uint) (updated-name (string-ascii 80)) (updated-dimensions uint) (updated-notes (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and curator has modification rights
    (asserts! (specimen-record-exists specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get collection-curator specimen-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Validate updated scientific nomenclature
    (asserts! (> (len updated-name) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len updated-name) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate updated measurements
    (asserts! (> updated-dimensions u0) ERR_INVALID_MEASUREMENTS)
    (asserts! (< updated-dimensions u2000000000) ERR_INVALID_MEASUREMENTS)

    ;; Validate updated research notes
    (asserts! (> (len updated-notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len updated-notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate updated genetic markers
    (asserts! (validate-genetic-markers updated-markers) ERR_INVALID_SPECIMEN_NAME)

    ;; Apply modifications to specimen record
    (map-set botanical-specimen-vault
      { specimen-id: specimen-id }
      (merge specimen-data { 
        scientific-name: updated-name, 
        specimen-dimensions: updated-dimensions, 
        research-notes: updated-notes, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from botanical vault permanently
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and curator has deletion authority
    (asserts! (specimen-record-exists specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get collection-curator specimen-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute permanent removal from vault
    (map-delete botanical-specimen-vault { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL FUNCTIONS
;; ===============================

;; Comprehensive specimen data visualization interface
(define-public (display-specimen-details (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate complete specimen visualization package
    (ok {
      display-mode: "Botanical Specimen Details",
      scientific-name: (get scientific-name specimen-data),
      collection-curator: (get collection-curator specimen-data),
      research-notes: (get research-notes specimen-data),
      genetic-identifiers: (get genetic-identifiers specimen-data)
    })
  )
)

;; Essential specimen information retrieval with minimal overhead
(define-public (fetch-basic-specimen-data (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen metrics for efficient queries
    (ok {
      scientific-name: (get scientific-name specimen-data),
      collection-curator: (get collection-curator specimen-data),
      specimen-dimensions: (get specimen-dimensions specimen-data)
    })
  )
)

;; Optimized specimen identification for citation purposes
(define-public (get-specimen-identity (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return minimal identification data for academic citations
    (ok {
      scientific-name: (get scientific-name specimen-data),
      collection-curator: (get collection-curator specimen-data)
    })
  )
)

;; Complete specimen visualization dataset generator
(define-public (create-specimen-visualization (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Assemble comprehensive visualization dataset
    (ok {
      name: (get scientific-name specimen-data),
      curator: (get collection-curator specimen-data),
      dimensions: (get specimen-dimensions specimen-data),
      notes: (get research-notes specimen-data),
      markers: (get genetic-identifiers specimen-data)
    })
  )
)

;; Research notes extraction utility
(define-public (get-research-notes (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-notes specimen-data))
  )
)

;; ===============================
;; VALIDATION AND UTILITY FUNCTIONS
;; ===============================

;; Pre-registration parameter validation service
(define-public (verify-registration-parameters (scientific-name (string-ascii 80)) (dimensions uint) (notes (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (begin
    ;; Validate scientific nomenclature compliance
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate morphological measurement ranges
    (asserts! (> dimensions u0) ERR_INVALID_MEASUREMENTS)
    (asserts! (< dimensions u2000000000) ERR_INVALID_MEASUREMENTS)

    ;; Validate research documentation standards
    (asserts! (> (len notes) u0) ERR_INVALID_SPECIMEN_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_SPECIMEN_NAME)

    ;; Validate genetic marker format requirements
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SPECIMEN_NAME)
    (ok true)
  )
)

