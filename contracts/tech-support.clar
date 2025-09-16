;; Educational Technology Support Smart Contract
;; Manages device management, software licensing, technical support, and digital literacy training

;; Define constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-NOT-AUTHORIZED (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-DEVICE-UNAVAILABLE (err u105))

;; Data variables
(define-data-var next-device-id uint u1)
(define-data-var next-ticket-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var next-training-id uint u1)

;; Define data maps
;; IT administrators
(define-map it-administrators
  { admin: principal }
  {
    name: (string-ascii 50),
    department: (string-ascii 50),
    role: (string-ascii 30),
    contact-info: (string-ascii 100),
    authorized: bool
  }
)

;; Device inventory
(define-map devices
  { device-id: uint }
  {
    device-type: (string-ascii 50),
    brand: (string-ascii 30),
    model: (string-ascii 50),
    serial-number: (string-ascii 50),
    purchase-date: uint,
    warranty-expiry: uint,
    assigned-to: (optional principal),
    location: (string-ascii 100),
    status: (string-ascii 20),
    last-maintenance: (optional uint)
  }
)

;; Software licenses
(define-map software-licenses
  { license-id: uint }
  {
    software-name: (string-ascii 100),
    vendor: (string-ascii 50),
    license-type: (string-ascii 30),
    total-licenses: uint,
    used-licenses: uint,
    expiry-date: uint,
    cost-per-license: uint,
    renewal-required: bool
  }
)

;; License assignments
(define-map license-assignments
  { license-id: uint, user: principal }
  {
    assignment-date: uint,
    device-id: (optional uint),
    status: (string-ascii 20),
    last-accessed: (optional uint)
  }
)

;; Support tickets
(define-map support-tickets
  { ticket-id: uint }
  {
    reporter: principal,
    category: (string-ascii 50),
    priority: (string-ascii 20),
    subject: (string-ascii 100),
    description: (string-ascii 500),
    device-id: (optional uint),
    assigned-tech: (optional principal),
    status: (string-ascii 30),
    created-date: uint,
    resolved-date: (optional uint),
    resolution-notes: (optional (string-ascii 300))
  }
)

;; Digital literacy training sessions
(define-map training-sessions
  { training-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    instructor: principal,
    scheduled-date: uint,
    duration-hours: uint,
    max-participants: uint,
    enrolled-count: uint,
    skill-level: (string-ascii 20),
    category: (string-ascii 50),
    status: (string-ascii 20)
  }
)

;; Training enrollments
(define-map training-enrollments
  { training-id: uint, participant: principal }
  {
    enrollment-date: uint,
    attendance-status: (string-ascii 20),
    completion-status: (string-ascii 20),
    certificate-issued: bool,
    feedback-rating: (optional uint)
  }
)

;; User profiles
(define-map user-profiles
  { user: principal }
  {
    name: (string-ascii 50),
    role: (string-ascii 30),
    department: (string-ascii 50),
    tech-skill-level: (string-ascii 20),
    contact-info: (string-ascii 100),
    active: bool
  }
)

;; Public functions

;; Register IT administrator (contract owner only)
(define-public (register-it-admin
    (admin principal)
    (name (string-ascii 50))
    (department (string-ascii 50))
    (role (string-ascii 30))
    (contact-info (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set it-administrators
      { admin: admin }
      {
        name: name,
        department: department,
        role: role,
        contact-info: contact-info,
        authorized: true
      }
    )
    (ok true)
  )
)

;; Add device to inventory (IT admins only)
(define-public (add-device
    (device-type (string-ascii 50))
    (brand (string-ascii 30))
    (model (string-ascii 50))
    (serial-number (string-ascii 50))
    (purchase-date uint)
    (warranty-expiry uint)
    (location (string-ascii 100)))
  (let
    (
      (device-id (var-get next-device-id))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set devices
      { device-id: device-id }
      {
        device-type: device-type,
        brand: brand,
        model: model,
        serial-number: serial-number,
        purchase-date: purchase-date,
        warranty-expiry: warranty-expiry,
        assigned-to: none,
        location: location,
        status: "available",
        last-maintenance: none
      }
    )
    
    (var-set next-device-id (+ device-id u1))
    (ok device-id)
  )
)

;; Assign device to user (IT admins only)
(define-public (assign-device (device-id uint) (user principal))
  (let
    (
      (device (unwrap! (map-get? devices { device-id: device-id }) ERR-NOT-FOUND))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
      (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR-NOT-FOUND))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status device) "available") ERR-DEVICE-UNAVAILABLE)
    (asserts! (get active user-profile) ERR-INVALID-STATUS)
    
    (map-set devices
      { device-id: device-id }
      (merge device {
        assigned-to: (some user),
        status: "assigned"
      })
    )
    (ok true)
  )
)

;; Add software license (IT admins only)
(define-public (add-software-license
    (software-name (string-ascii 100))
    (vendor (string-ascii 50))
    (license-type (string-ascii 30))
    (total-licenses uint)
    (expiry-date uint)
    (cost-per-license uint))
  (let
    (
      (license-id (var-get next-license-id))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set software-licenses
      { license-id: license-id }
      {
        software-name: software-name,
        vendor: vendor,
        license-type: license-type,
        total-licenses: total-licenses,
        used-licenses: u0,
        expiry-date: expiry-date,
        cost-per-license: cost-per-license,
        renewal-required: false
      }
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Assign license to user (IT admins only)
(define-public (assign-license (license-id uint) (user principal) (device-id (optional uint)))
  (let
    (
      (license (unwrap! (map-get? software-licenses { license-id: license-id }) ERR-NOT-FOUND))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
      (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR-NOT-FOUND))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    (asserts! (< (get used-licenses license) (get total-licenses license)) ERR-INVALID-STATUS)
    (asserts! (get active user-profile) ERR-INVALID-STATUS)
    (asserts! (is-none (map-get? license-assignments { license-id: license-id, user: user })) ERR-ALREADY-EXISTS)
    
    ;; Create license assignment
    (map-set license-assignments
      { license-id: license-id, user: user }
      {
        assignment-date: burn-block-height,
        device-id: device-id,
        status: "active",
        last-accessed: none
      }
    )
    
    ;; Update license usage count
    (map-set software-licenses
      { license-id: license-id }
      (merge license { used-licenses: (+ (get used-licenses license) u1) })
    )
    
    (ok true)
  )
)

;; Create support ticket (users and admins)
(define-public (create-support-ticket
    (category (string-ascii 50))
    (priority (string-ascii 20))
    (subject (string-ascii 100))
    (description (string-ascii 500))
    (device-id (optional uint)))
  (let
    (
      (ticket-id (var-get next-ticket-id))
    )
    (map-set support-tickets
      { ticket-id: ticket-id }
      {
        reporter: tx-sender,
        category: category,
        priority: priority,
        subject: subject,
        description: description,
        device-id: device-id,
        assigned-tech: none,
        status: "open",
        created-date: burn-block-height,
        resolved-date: none,
        resolution-notes: none
      }
    )
    
    (var-set next-ticket-id (+ ticket-id u1))
    (ok ticket-id)
  )
)

;; Assign ticket to technician (IT admins only)
(define-public (assign-ticket (ticket-id uint) (technician principal))
  (let
    (
      (ticket (unwrap! (map-get? support-tickets { ticket-id: ticket-id }) ERR-NOT-FOUND))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
      (tech-profile (unwrap! (map-get? user-profiles { user: technician }) ERR-NOT-FOUND))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    (asserts! (get active tech-profile) ERR-INVALID-STATUS)
    
    (map-set support-tickets
      { ticket-id: ticket-id }
      (merge ticket {
        assigned-tech: (some technician),
        status: "assigned"
      })
    )
    (ok true)
  )
)

;; Resolve support ticket (assigned technician or IT admin)
(define-public (resolve-ticket (ticket-id uint) (resolution-notes (string-ascii 300)))
  (let
    (
      (ticket (unwrap! (map-get? support-tickets { ticket-id: ticket-id }) ERR-NOT-FOUND))
      (is-assigned-tech (is-eq (some tx-sender) (get assigned-tech ticket)))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
      (is-admin (and (is-some admin-data) (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED))))
    )
    (asserts! (or is-assigned-tech is-admin) ERR-NOT-AUTHORIZED)
    
    (map-set support-tickets
      { ticket-id: ticket-id }
      (merge ticket {
        status: "resolved",
        resolved-date: (some burn-block-height),
        resolution-notes: (some resolution-notes)
      })
    )
    (ok true)
  )
)

;; Create training session (IT admins only)
(define-public (create-training-session
    (title (string-ascii 100))
    (description (string-ascii 300))
    (scheduled-date uint)
    (duration-hours uint)
    (max-participants uint)
    (skill-level (string-ascii 20))
    (category (string-ascii 50)))
  (let
    (
      (training-id (var-get next-training-id))
      (admin-data (map-get? it-administrators { admin: tx-sender }))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set training-sessions
      { training-id: training-id }
      {
        title: title,
        description: description,
        instructor: tx-sender,
        scheduled-date: scheduled-date,
        duration-hours: duration-hours,
        max-participants: max-participants,
        enrolled-count: u0,
        skill-level: skill-level,
        category: category,
        status: "scheduled"
      }
    )
    
    (var-set next-training-id (+ training-id u1))
    (ok training-id)
  )
)

;; Enroll in training session (users)
(define-public (enroll-in-training (training-id uint))
  (let
    (
      (training (unwrap! (map-get? training-sessions { training-id: training-id }) ERR-NOT-FOUND))
      (user-profile (unwrap! (map-get? user-profiles { user: tx-sender }) ERR-NOT-FOUND))
    )
    (asserts! (get active user-profile) ERR-INVALID-STATUS)
    (asserts! (is-eq (get status training) "scheduled") ERR-INVALID-STATUS)
    (asserts! (< (get enrolled-count training) (get max-participants training)) ERR-INVALID-STATUS)
    (asserts! (is-none (map-get? training-enrollments { training-id: training-id, participant: tx-sender })) ERR-ALREADY-EXISTS)
    
    ;; Create enrollment
    (map-set training-enrollments
      { training-id: training-id, participant: tx-sender }
      {
        enrollment-date: burn-block-height,
        attendance-status: "enrolled",
        completion-status: "pending",
        certificate-issued: false,
        feedback-rating: none
      }
    )
    
    ;; Update enrollment count
    (map-set training-sessions
      { training-id: training-id }
      (merge training { enrolled-count: (+ (get enrolled-count training) u1) })
    )
    
    (ok true)
  )
)

;; Register user profile
(define-public (register-user
    (name (string-ascii 50))
    (role (string-ascii 30))
    (department (string-ascii 50))
    (tech-skill-level (string-ascii 20))
    (contact-info (string-ascii 100)))
  (begin
    (map-set user-profiles
      { user: tx-sender }
      {
        name: name,
        role: role,
        department: department,
        tech-skill-level: tech-skill-level,
        contact-info: contact-info,
        active: true
      }
    )
    (ok true)
  )
)

;; Read-only functions

;; Get device details
(define-read-only (get-device (device-id uint))
  (map-get? devices { device-id: device-id })
)

;; Get software license
(define-read-only (get-license (license-id uint))
  (map-get? software-licenses { license-id: license-id })
)

;; Get support ticket
(define-read-only (get-ticket (ticket-id uint))
  (map-get? support-tickets { ticket-id: ticket-id })
)

;; Get training session
(define-read-only (get-training (training-id uint))
  (map-get? training-sessions { training-id: training-id })
)

;; Get user profile
(define-read-only (get-user (user principal))
  (map-get? user-profiles { user: user })
)

;; Get license assignment
(define-read-only (get-license-assignment (license-id uint) (user principal))
  (map-get? license-assignments { license-id: license-id, user: user })
)

;; Get next IDs
(define-read-only (get-next-device-id)
  (var-get next-device-id)
)

(define-read-only (get-next-ticket-id)
  (var-get next-ticket-id)
)

(define-read-only (get-next-license-id)
  (var-get next-license-id)
)

(define-read-only (get-next-training-id)
  (var-get next-training-id)
)


;; title: tech-support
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

