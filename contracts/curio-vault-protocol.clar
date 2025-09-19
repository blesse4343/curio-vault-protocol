;; Peer-to-Peer Curio Management System
;; Each artifact maintains immutable provenance and customizable categorization schemas

;; -----------------------------
;; CORE PROTOCOL CONSTANTS
;; -----------------------------

;; Administrative privileges reserved for contract deployer
(define-constant PROTOCOL_OVERSEER tx-sender)

;; System response codes for operational feedback
(define-constant ERR_ASSET_NOT_FOUND (err u301))
(define-constant ERR_PRIVILEGED_ACTION_ONLY (err u307))
(define-constant ERR_DUPLICATE_ASSET_DETECTED (err u302))
(define-constant ERR_MALFORMED_IDENTIFIER (err u303))
(define-constant ERR_MEASUREMENT_OUT_OF_BOUNDS (err u304))
(define-constant ERR_UNAUTHORIZED_OPERATION (err u305))
(define-constant ERR_INVALID_RECIPIENT (err u306))
(define-constant ERR_ACCESS_DENIED (err u308))

;; -----------------------------
;; STORAGE INFRASTRUCTURE
;; -----------------------------

;; Global counter tracking total registered artifacts
(define-data-var total_artifact_tally uint u0)

;; Core data repository mapping artifact identifiers to comprehensive metadata
(define-map digital_artifact_vault
  { artifact_identifier: uint }
  {
    designation: (string-ascii 64),
    originator: principal,
    measurement_value: uint,
    genesis_block: uint,
    descriptive_metadata: (string-ascii 128),
    taxonomy_tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix governing viewing permissions per artifact and principal
(define-map access_control_matrix
  { artifact_identifier: uint, authorized_entity: principal }
  { viewing_enabled: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION MECHANISMS
;; -----------------------------

;; Confirms presence of artifact in primary storage vault
(define-private (artifact_presence_check (target_artifact uint))
  (is-some (map-get? digital_artifact_vault { artifact_identifier: target_artifact }))
)

;; Validates originator credentials for specific artifact
(define-private (validate_originator_rights (target_artifact uint) (claiming_principal principal))
  (match (map-get? digital_artifact_vault { artifact_identifier: target_artifact })
    located_record (is-eq (get originator located_record) claiming_principal)
    false
  )
)

;; Extracts measurement specifications for designated artifact
(define-private (extract_measurement_data (target_artifact uint))
  (default-to u0 
    (get measurement_value 
      (map-get? digital_artifact_vault { artifact_identifier: target_artifact })
    )
  )
)

;; Performs individual taxonomy tag compliance verification
(define-private (taxonomy_tag_compliance (individual_tag (string-ascii 32)))
  (and 
    (> (len individual_tag) u0)
    (< (len individual_tag) u33)
  )
)

;; Comprehensive validation suite for taxonomy collections
(define-private (validate_taxonomy_collection (tag_collection (list 10 (string-ascii 32))))
  (and
    (> (len tag_collection) u0)
    (<= (len tag_collection) u10)
    (is-eq (len (filter taxonomy_tag_compliance tag_collection)) (len tag_collection))
  )
)

;; String boundary validation utility for text fields
(define-private (text_boundary_validation (input_text (string-ascii 64)) (minimum_threshold uint) (maximum_threshold uint))
  (and 
    (>= (len input_text) minimum_threshold)
    (<= (len input_text) maximum_threshold)
  )
)

;; Atomic counter increment operation with previous value return
(define-private (advance_artifact_counter)
  (let ((current_tally (var-get total_artifact_tally)))
    (var-set total_artifact_tally (+ current_tally u1))
    (ok current_tally)
  )
)

;; -----------------------------
;; PUBLIC API ENDPOINTS
;; -----------------------------

;; Primary artifact registration endpoint with comprehensive validation
(define-public (catalog_new_artifact (asset_designation (string-ascii 64)) (dimensional_spec uint) (metadata_description (string-ascii 128)) (classification_tags (list 10 (string-ascii 32))))
  (let
    (
      (next_artifact_id (+ (var-get total_artifact_tally) u1))
    )
    ;; Multi-stage input validation protocol
    (asserts! (and (> (len asset_designation) u0) (< (len asset_designation) u65)) ERR_MALFORMED_IDENTIFIER)
    (asserts! (and (> dimensional_spec u0) (< dimensional_spec u1000000000)) ERR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (and (> (len metadata_description) u0) (< (len metadata_description) u129)) ERR_MALFORMED_IDENTIFIER)
    (asserts! (validate_taxonomy_collection classification_tags) ERR_MALFORMED_IDENTIFIER)

    ;; Atomic artifact record creation
    (map-insert digital_artifact_vault
      { artifact_identifier: next_artifact_id }
      {
        designation: asset_designation,
        originator: tx-sender,
        measurement_value: dimensional_spec,
        genesis_block: block-height,
        descriptive_metadata: metadata_description,
        taxonomy_tags: classification_tags
      }
    )

    ;; Establish foundational access permissions for originator
    (map-insert access_control_matrix
      { artifact_identifier: next_artifact_id, authorized_entity: tx-sender }
      { viewing_enabled: true }
    )

    ;; Update global artifact registry counter
    (var-set total_artifact_tally next_artifact_id)
    (ok next_artifact_id)
  )
)

;; Metadata retrieval service for authenticated requests
(define-public (retrieve_artifact_metadata (target_artifact uint))
  (let
    (
      (artifact_record (unwrap! (map-get? digital_artifact_vault { artifact_identifier: target_artifact }) ERR_ASSET_NOT_FOUND))
    )
    (ok (get descriptive_metadata artifact_record))
  )
)

;; Access permission verification service
(define-public (check_access_authorization (target_artifact uint) (querying_principal principal))
  (let
    (
      (permission_record (map-get? access_control_matrix { artifact_identifier: target_artifact, authorized_entity: querying_principal }))
    )
    (ok (is-some permission_record))
  )
)

;; Taxonomy enumeration service for artifact classification analysis
(define-public (enumerate_taxonomy_elements (target_artifact uint))
  (let
    (
      (artifact_record (unwrap! (map-get? digital_artifact_vault { artifact_identifier: target_artifact }) ERR_ASSET_NOT_FOUND))
    )
    (ok (len (get taxonomy_tags artifact_record)))
  )
)

;; Designation format compliance verification utility
(define-public (verify_designation_compliance (proposed_designation (string-ascii 64)))
  (ok (and (> (len proposed_designation) u0) (<= (len proposed_designation) u64)))
)

;; Ownership transition protocol with comprehensive validation
(define-public (execute_ownership_transfer (target_artifact uint) (successor_principal principal))
  (let
    (
      (current_record (unwrap! (map-get? digital_artifact_vault { artifact_identifier: target_artifact }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (artifact_presence_check target_artifact) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get originator current_record) tx-sender) ERR_UNAUTHORIZED_OPERATION)

    ;; Execute atomic ownership record modification
    (map-set digital_artifact_vault
      { artifact_identifier: target_artifact }
      (merge current_record { originator: successor_principal })
    )
    (ok true)
  )
)

;; Comprehensive artifact metadata modification service
(define-public (update_artifact_specifications (target_artifact uint) (revised_designation (string-ascii 64)) (revised_measurement uint) (revised_metadata (string-ascii 128)) (revised_taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (existing_record (unwrap! (map-get? digital_artifact_vault { artifact_identifier: target_artifact }) ERR_ASSET_NOT_FOUND))
    )
    ;; Exhaustive pre-modification validation sequence
    (asserts! (artifact_presence_check target_artifact) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get originator existing_record) tx-sender) ERR_UNAUTHORIZED_OPERATION)
    (asserts! (and (> (len revised_designation) u0) (< (len revised_designation) u65)) ERR_MALFORMED_IDENTIFIER)
    (asserts! (and (> revised_measurement u0) (< revised_measurement u1000000000)) ERR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (and (> (len revised_metadata) u0) (< (len revised_metadata) u129)) ERR_MALFORMED_IDENTIFIER)
    (asserts! (validate_taxonomy_collection revised_taxonomy) ERR_MALFORMED_IDENTIFIER)

    ;; Execute comprehensive metadata update operation
    (map-set digital_artifact_vault
      { artifact_identifier: target_artifact }
      (merge existing_record { 
        designation: revised_designation, 
        measurement_value: revised_measurement, 
        descriptive_metadata: revised_metadata, 
        taxonomy_tags: revised_taxonomy 
      })
    )
    (ok true)
  )
)

;; Permanent artifact removal protocol with authorization verification
(define-public (purge_artifact_record (target_artifact uint))
  (let
    (
      (target_record (unwrap! (map-get? digital_artifact_vault { artifact_identifier: target_artifact }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (artifact_presence_check target_artifact) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get originator target_record) tx-sender) ERR_UNAUTHORIZED_OPERATION)

    ;; Execute irreversible artifact record deletion
    (map-delete digital_artifact_vault { artifact_identifier: target_artifact })
    (ok true)
  )
)

