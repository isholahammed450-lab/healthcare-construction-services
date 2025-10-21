(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))

(define-map projects
  { project-id: uint }
  {
    facility-name: (string-ascii 100),
    contractor: principal,
    compliance-status: (string-ascii 20),
    infection-control-passed: bool,
    equipment-integrated: bool,
    commissioning-complete: bool,
    created-at: uint
  }
)

(define-map regulatory-checks
  { project-id: uint, check-type: (string-ascii 50) }
  {
    passed: bool,
    inspector: principal,
    checked-at: uint,
    notes: (string-ascii 200)
  }
)

(define-data-var project-nonce uint u0)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-regulatory-check (project-id uint) (check-type (string-ascii 50)))
  (map-get? regulatory-checks { project-id: project-id, check-type: check-type })
)

(define-public (register-project (facility-name (string-ascii 100)) (contractor principal))
  (let
    (
      (project-id (+ (var-get project-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? projects { project-id: project-id })) err-already-exists)
    (map-set projects
      { project-id: project-id }
      {
        facility-name: facility-name,
        contractor: contractor,
        compliance-status: "pending",
        infection-control-passed: false,
        equipment-integrated: false,
        commissioning-complete: false,
        created-at: stacks-block-height
      }
    )
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

(define-public (record-regulatory-check 
  (project-id uint) 
  (check-type (string-ascii 50)) 
  (passed bool) 
  (notes (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? projects { project-id: project-id })) err-not-found)
    (map-set regulatory-checks
      { project-id: project-id, check-type: check-type }
      {
        passed: passed,
        inspector: tx-sender,
        checked-at: stacks-block-height,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-public (update-compliance-milestone 
  (project-id uint) 
  (milestone (string-ascii 20)) 
  (status bool))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (if (is-eq milestone "infection-control")
      (begin
        (map-set projects { project-id: project-id }
          (merge project { infection-control-passed: status }))
        (ok true)
      )
      (if (is-eq milestone "equipment")
        (begin
          (map-set projects { project-id: project-id }
            (merge project { equipment-integrated: status }))
          (ok true)
        )
        (if (is-eq milestone "commissioning")
          (begin
            (map-set projects { project-id: project-id }
              (merge project { commissioning-complete: status }))
            (ok true)
          )
          err-invalid-status
        )
      )
    )
  )
)

(define-public (finalize-compliance (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get infection-control-passed project) err-invalid-status)
    (asserts! (get equipment-integrated project) err-invalid-status)
    (asserts! (get commissioning-complete project) err-invalid-status)
    (map-set projects
      { project-id: project-id }
      (merge project { compliance-status: "approved" })
    )
    (ok true)
  )
)


;; title: construction-compliance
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

