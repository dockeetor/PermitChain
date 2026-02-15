;; title: PermitChain
;; version: 1.0.0
;; summary: Construction authorization coordination platform for spatial utilization approval and building permit ratification
;; description: Manages building permits with oracle-verified compliance and staged approval workflows

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PERMIT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STAGE (err u102))
(define-constant ERR-ALREADY-APPROVED (err u103))
(define-constant ERR-ALREADY-REJECTED (err u104))
(define-constant ERR-ORACLE-NOT-VERIFIED (err u105))
(define-constant ERR-INVALID-ORACLE (err u106))
(define-constant ERR-PERMIT-ALREADY-EXISTS (err u107))
(define-constant ERR-CANNOT-TRANSITION (err u108))
(define-constant ERR-HISTORY-ENTRY-FAILED (err u109))

;; Permit stages
(define-constant STAGE-SUBMITTED u0)
(define-constant STAGE-PRELIMINARY-REVIEW u1)
(define-constant STAGE-COMPLIANCE-CHECK u2)
(define-constant STAGE-FINAL-APPROVAL u3)
(define-constant STAGE-APPROVED u4)
(define-constant STAGE-REJECTED u5)

;; data vars
;;
(define-data-var permit-nonce uint u0)

;; data maps
;;

;; Permit applications
(define-map permits
    { permit-id: uint }
    {
        applicant: principal,
        property-address: (string-ascii 256),
        project-description: (string-ascii 512),
        spatial-coordinates: (string-ascii 128),
        current-stage: uint,
        created-at: uint,
        updated-at: uint,
        is-approved: bool,
        is-rejected: bool
    }
)

;; Stage approvals tracking
(define-map stage-approvals
    { permit-id: uint, stage: uint }
    {
        approver: principal,
        approved-at: uint,
        comments: (string-ascii 256)
    }
)

;; Oracle verifications
(define-map oracle-verifications
    { permit-id: uint }
    {
        oracle: principal,
        verified: bool,
        compliance-score: uint,
        verification-data: (string-ascii 512),
        verified-at: uint
    }
)

;; Authorized approvers for each stage
(define-map stage-approvers
    { stage: uint, approver: principal }
    { authorized: bool }
)

;; Authorized oracles
(define-map authorized-oracles
    { oracle: principal }
    { authorized: bool }
)

;; Permit history log
(define-map permit-history
    { permit-id: uint, entry-id: uint }
    {
        action: (string-ascii 64),
        actor: principal,
        timestamp: uint,
        details: (string-ascii 256)
    }
)

;; History entry counter per permit
(define-map permit-history-count
    { permit-id: uint }
    { count: uint }
)

;; public functions
;;

;; Initialize contract - set up default approvers
(define-public (initialize)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        ;; Set contract owner as authorized approver for all stages
        (map-set stage-approvers { stage: STAGE-PRELIMINARY-REVIEW, approver: CONTRACT-OWNER } { authorized: true })
        (map-set stage-approvers { stage: STAGE-COMPLIANCE-CHECK, approver: CONTRACT-OWNER } { authorized: true })
        (map-set stage-approvers { stage: STAGE-FINAL-APPROVAL, approver: CONTRACT-OWNER } { authorized: true })
        (ok true)
    )
)

;; Submit a new permit application
(define-public (submit-permit (property-address (string-ascii 256))
                              (project-description (string-ascii 512))
                              (spatial-coordinates (string-ascii 128)))
    (let
        (
            (permit-id (+ (var-get permit-nonce) u1))
        )
        (asserts! (is-none (map-get? permits { permit-id: permit-id })) ERR-PERMIT-ALREADY-EXISTS)

        ;; Create permit
        (map-set permits
            { permit-id: permit-id }
            {
                applicant: tx-sender,
                property-address: property-address,
                project-description: project-description,
                spatial-coordinates: spatial-coordinates,
                current-stage: STAGE-SUBMITTED,
                created-at: stacks-block-height,
                updated-at: stacks-block-height,
                is-approved: false,
                is-rejected: false
            }
        )

        ;; Initialize history count
        (map-set permit-history-count { permit-id: permit-id } { count: u0 })

        ;; Add history entry
        (unwrap! (add-history-entry permit-id "SUBMITTED" tx-sender "Permit application submitted") ERR-HISTORY-ENTRY-FAILED)

        ;; Update nonce
        (var-set permit-nonce permit-id)

        (ok permit-id)
    )
)

;; Approve a stage and move to next stage
(define-public (approve-stage (permit-id uint) (comments (string-ascii 256)))
    (let
        (
            (permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND))
            (current-stage (get current-stage permit))
            (next-stage (+ current-stage u1))
        )
        ;; Validate approver authorization
        (asserts! (is-authorized-approver current-stage tx-sender) ERR-NOT-AUTHORIZED)

        ;; Validate permit is not already approved or rejected
        (asserts! (not (get is-approved permit)) ERR-ALREADY-APPROVED)
        (asserts! (not (get is-rejected permit)) ERR-ALREADY-REJECTED)

        ;; Validate current stage is valid for approval
        (asserts! (and (>= current-stage STAGE-SUBMITTED) (< current-stage STAGE-APPROVED)) ERR-INVALID-STAGE)

        ;; Record stage approval
        (map-set stage-approvals
            { permit-id: permit-id, stage: current-stage }
            {
                approver: tx-sender,
                approved-at: stacks-block-height,
                comments: comments
            }
        )

        ;; Update permit stage
        (map-set permits
            { permit-id: permit-id }
            (merge permit {
                current-stage: next-stage,
                updated-at: stacks-block-height,
                is-approved: (is-eq next-stage STAGE-APPROVED)
            })
        )

        ;; Add history entry
        (unwrap! (add-history-entry permit-id "STAGE_APPROVED" tx-sender comments) ERR-HISTORY-ENTRY-FAILED)

        (ok true)
    )
)

;; Reject a permit at any stage
(define-public (reject-permit (permit-id uint) (reason (string-ascii 256)))
    (let
        (
            (permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND))
            (current-stage (get current-stage permit))
        )
        ;; Validate approver authorization
        (asserts! (is-authorized-approver current-stage tx-sender) ERR-NOT-AUTHORIZED)

        ;; Validate permit is not already approved or rejected
        (asserts! (not (get is-approved permit)) ERR-ALREADY-APPROVED)
        (asserts! (not (get is-rejected permit)) ERR-ALREADY-REJECTED)

        ;; Update permit to rejected
        (map-set permits
            { permit-id: permit-id }
            (merge permit {
                current-stage: STAGE-REJECTED,
                updated-at: stacks-block-height,
                is-rejected: true
            })
        )

        ;; Add history entry
        (unwrap! (add-history-entry permit-id "REJECTED" tx-sender reason) ERR-HISTORY-ENTRY-FAILED)

        (ok true)
    )
)

;; Oracle verification submission
(define-public (submit-oracle-verification
                (permit-id uint)
                (compliance-score uint)
                (verification-data (string-ascii 512)))
    (let
        (
            (permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND))
        )
        ;; Validate oracle is authorized
        (asserts! (is-authorized-oracle tx-sender) ERR-INVALID-ORACLE)

        ;; Record oracle verification
        (map-set oracle-verifications
            { permit-id: permit-id }
            {
                oracle: tx-sender,
                verified: true,
                compliance-score: compliance-score,
                verification-data: verification-data,
                verified-at: stacks-block-height
            }
        )

        ;; Add history entry
        (unwrap! (add-history-entry permit-id "ORACLE_VERIFIED" tx-sender "Oracle verification submitted") ERR-HISTORY-ENTRY-FAILED)

        (ok true)
    )
)

;; Admin: Add authorized approver for a stage
(define-public (add-stage-approver (stage uint) (approver principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (<= stage STAGE-FINAL-APPROVAL) ERR-INVALID-STAGE)
        (ok (map-set stage-approvers { stage: stage, approver: approver } { authorized: true }))
    )
)

;; Admin: Remove authorized approver for a stage
(define-public (remove-stage-approver (stage uint) (approver principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (ok (map-delete stage-approvers { stage: stage, approver: approver }))
    )
)

;; Admin: Add authorized oracle
(define-public (add-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (ok (map-set authorized-oracles { oracle: oracle } { authorized: true }))
    )
)

;; Admin: Remove authorized oracle
(define-public (remove-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (ok (map-delete authorized-oracles { oracle: oracle }))
    )
)

;; read only functions
;;

;; Get permit details
(define-read-only (get-permit (permit-id uint))
    (ok (map-get? permits { permit-id: permit-id }))
)

;; Get stage approval details
(define-read-only (get-stage-approval (permit-id uint) (stage uint))
    (ok (map-get? stage-approvals { permit-id: permit-id, stage: stage }))
)

;; Get oracle verification
(define-read-only (get-oracle-verification (permit-id uint))
    (ok (map-get? oracle-verifications { permit-id: permit-id }))
)

;; Check if address is authorized approver for stage
(define-read-only (is-authorized-approver (stage uint) (approver principal))
    (default-to false (get authorized (map-get? stage-approvers { stage: stage, approver: approver })))
)

;; Check if address is authorized oracle
(define-read-only (is-authorized-oracle (oracle principal))
    (default-to false (get authorized (map-get? authorized-oracles { oracle: oracle })))
)

;; Get current permit nonce
(define-read-only (get-permit-nonce)
    (ok (var-get permit-nonce))
)

;; Get permit history entry
(define-read-only (get-history-entry (permit-id uint) (entry-id uint))
    (ok (map-get? permit-history { permit-id: permit-id, entry-id: entry-id }))
)

;; Get permit history count
(define-read-only (get-history-count (permit-id uint))
    (ok (default-to u0 (get count (map-get? permit-history-count { permit-id: permit-id }))))
)

;; Check if permit has oracle verification
(define-read-only (has-oracle-verification (permit-id uint))
    (ok (is-some (map-get? oracle-verifications { permit-id: permit-id })))
)

;; Get permit status summary
(define-read-only (get-permit-status (permit-id uint))
    (match (map-get? permits { permit-id: permit-id })
        permit (ok {
            permit-id: permit-id,
            current-stage: (get current-stage permit),
            is-approved: (get is-approved permit),
            is-rejected: (get is-rejected permit),
            has-oracle-verification: (is-some (map-get? oracle-verifications { permit-id: permit-id }))
        })
        ERR-PERMIT-NOT-FOUND
    )
)

;; private functions
;;

;; Add history entry for a permit
(define-private (add-history-entry (permit-id uint)
                                   (action (string-ascii 64))
                                   (actor principal)
                                   (details (string-ascii 256)))
    (let
        (
            (current-count (default-to u0 (get count (map-get? permit-history-count { permit-id: permit-id }))))
            (new-count (+ current-count u1))
        )
        ;; Add history entry
        (map-set permit-history
            { permit-id: permit-id, entry-id: new-count }
            {
                action: action,
                actor: actor,
                timestamp: stacks-block-height,
                details: details
            }
        )

        ;; Update history count
        (map-set permit-history-count { permit-id: permit-id } { count: new-count })

        (ok true)
    )
)
