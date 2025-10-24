;; On-chain Witness Statement Contract
;; A decentralized system for recording and managing witness statements

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-witness (err u104))
(define-constant err-statement-locked (err u105))
(define-constant err-invalid-status (err u106))
(define-constant err-invalid-input (err u107))

;; Data Variables
(define-data-var statement-nonce uint u0)
(define-data-var contract-paused bool false)

;; Data Maps
(define-map witness-statements
    { statement-id: uint }
    {
        witness: principal,
        case-id: (string-ascii 64),
        statement-hash: (buff 32),
        statement-text: (string-utf8 1000),
        timestamp: uint,
        block-height: uint,
        status: (string-ascii 20),
        is-locked: bool,
        verified-by: (optional principal)
    }
)

(define-map witness-credentials
    { witness: principal }
    {
        name: (string-utf8 100),
        credential-hash: (buff 32),
        registration-date: uint,
        is-verified: bool,
        statement-count: uint
    }
)

(define-map case-statements
    { case-id: (string-ascii 64) }
    {
        statement-ids: (list 50 uint),
        created-at: uint,
        case-status: (string-ascii 20)
    }
)

(define-map statement-endorsements
    { statement-id: uint, endorser: principal }
    {
        endorsed-at: uint,
        endorsement-note: (string-utf8 200)
    }
)

(define-map authorized-verifiers
    { verifier: principal }
    {
        authorized-at: uint,
        authorized-by: principal,
        is-active: bool
    }
)

;; Read-only functions

(define-read-only (get-statement (statement-id uint))
    (ok (map-get? witness-statements { statement-id: statement-id }))
)

(define-read-only (get-witness-credentials (witness principal))
    (ok (map-get? witness-credentials { witness: witness }))
)

(define-read-only (get-case-statements (case-id (string-ascii 64)))
    (ok (map-get? case-statements { case-id: case-id }))
)

(define-read-only (get-endorsement (statement-id uint) (endorser principal))
    (ok (map-get? statement-endorsements { statement-id: statement-id, endorser: endorser }))
)

(define-read-only (is-verifier-authorized (verifier principal))
    (match (map-get? authorized-verifiers { verifier: verifier })
        auth-data (ok (get is-active auth-data))
        (ok false)
    )
)

(define-read-only (get-current-nonce)
    (ok (var-get statement-nonce))
)

(define-read-only (is-contract-paused)
    (ok (var-get contract-paused))
)

(define-read-only (get-statement-count-for-witness (witness principal))
    (match (map-get? witness-credentials { witness: witness })
        cred-data (ok (get statement-count cred-data))
        (ok u0)
    )
)

;; Private functions

(define-private (increment-nonce)
    (let ((current-nonce (var-get statement-nonce)))
        (var-set statement-nonce (+ current-nonce u1))
        current-nonce
    )
)

(define-private (is-statement-owner (statement-id uint) (caller principal))
    (match (map-get? witness-statements { statement-id: statement-id })
        statement-data (is-eq (get witness statement-data) caller)
        false
    )
)

(define-private (increment-witness-statement-count (witness principal))
    (match (map-get? witness-credentials { witness: witness })
        cred-data 
        (begin
            (map-set witness-credentials
                { witness: witness }
                (merge cred-data { statement-count: (+ (get statement-count cred-data) u1) })
            )
            true
        )
        false
    )
)

;; Input validation functions
(define-private (validate-name (name (string-utf8 100)))
    (> (len name) u0)
)

(define-private (validate-hash (hash (buff 32)))
    (is-eq (len hash) u32)
)

(define-private (validate-case-id (case-id (string-ascii 64)))
    (and 
        (> (len case-id) u0)
        (<= (len case-id) u64)
    )
)

(define-private (validate-statement-text (text (string-utf8 1000)))
    (and
        (> (len text) u0)
        (<= (len text) u1000)
    )
)

(define-private (validate-note (note (string-utf8 200)))
    (<= (len note) u200)
)

(define-private (validate-status (status (string-ascii 20)))
    (and
        (> (len status) u0)
        (<= (len status) u20)
    )
)

(define-private (validate-statement-id (statement-id uint))
    (< statement-id (var-get statement-nonce))
)

(define-private (validate-principal (principal-input principal))
    ;; Check that the principal is not a standard principal with all zeros
    ;; This is a basic check - in production you might want more sophisticated validation
    (not (is-eq principal-input 'SP000000000000000000002Q6VF78))
)

;; Public functions

(define-public (register-witness (name (string-utf8 100)) (credential-hash (buff 32)))
    (let ((witness tx-sender))
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-name name) err-invalid-input)
        (asserts! (validate-hash credential-hash) err-invalid-input)
        (asserts! (is-none (map-get? witness-credentials { witness: witness })) err-already-exists)
        (ok (map-set witness-credentials
            { witness: witness }
            {
                name: name,
                credential-hash: credential-hash,
                registration-date: stacks-block-height,
                is-verified: false,
                statement-count: u0
            }
        ))
    )
)

(define-public (submit-statement 
    (case-id (string-ascii 64))
    (statement-text (string-utf8 1000))
    (statement-hash (buff 32)))
    (let (
        (statement-id (increment-nonce))
        (witness tx-sender)
    )
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-case-id case-id) err-invalid-input)
        (asserts! (validate-statement-text statement-text) err-invalid-input)
        (asserts! (validate-hash statement-hash) err-invalid-input)
        (asserts! (is-some (map-get? witness-credentials { witness: witness })) err-invalid-witness)
        
        ;; Create the statement
        (map-set witness-statements
            { statement-id: statement-id }
            {
                witness: witness,
                case-id: case-id,
                statement-hash: statement-hash,
                statement-text: statement-text,
                timestamp: stacks-block-height,
                block-height: stacks-block-height,
                status: "pending",
                is-locked: false,
                verified-by: none
            }
        )
        
        ;; Update case statements
        (match (map-get? case-statements { case-id: case-id })
            case-data
            (map-set case-statements
                { case-id: case-id }
                (merge case-data { 
                    statement-ids: (unwrap-panic (as-max-len? 
                        (append (get statement-ids case-data) statement-id) 
                        u50))
                })
            )
            (map-set case-statements
                { case-id: case-id }
                {
                    statement-ids: (list statement-id),
                    created-at: stacks-block-height,
                    case-status: "active"
                }
            )
        )
        
        ;; Increment witness statement count
        (increment-witness-statement-count witness)
        
        (ok statement-id)
    )
)

(define-public (verify-statement (statement-id uint))
    (let (
        (verifier tx-sender)
        (validated-id statement-id)
    )
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-statement-id validated-id) err-invalid-input)
        (let ((statement (unwrap! (map-get? witness-statements { statement-id: validated-id }) err-not-found)))
            (asserts! (unwrap! (is-verifier-authorized verifier) err-unauthorized) err-unauthorized)
            (asserts! (not (get is-locked statement)) err-statement-locked)
            
            (ok (map-set witness-statements
                { statement-id: validated-id }
                (merge statement {
                    status: "verified",
                    verified-by: (some verifier),
                    is-locked: true
                })
            ))
        )
    )
)

(define-public (endorse-statement (statement-id uint) (note (string-utf8 200)))
    (let (
        (endorser tx-sender)
        (validated-id statement-id)
    )
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-statement-id validated-id) err-invalid-input)
        (asserts! (validate-note note) err-invalid-input)
        (let ((statement (unwrap! (map-get? witness-statements { statement-id: validated-id }) err-not-found)))
            (asserts! (is-some (map-get? witness-credentials { witness: endorser })) err-invalid-witness)
            (asserts! (is-none (map-get? statement-endorsements 
                { statement-id: validated-id, endorser: endorser })) err-already-exists)
            
            (ok (map-set statement-endorsements
                { statement-id: validated-id, endorser: endorser }
                {
                    endorsed-at: stacks-block-height,
                    endorsement-note: note
                }
            ))
        )
    )
)

(define-public (update-statement-status (statement-id uint) (new-status (string-ascii 20)))
    (let (
        (validated-id statement-id)
    )
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-statement-id validated-id) err-invalid-input)
        (asserts! (validate-status new-status) err-invalid-input)
        (let ((statement (unwrap! (map-get? witness-statements { statement-id: validated-id }) err-not-found)))
            (asserts! (or 
                (is-statement-owner validated-id tx-sender)
                (unwrap! (is-verifier-authorized tx-sender) err-unauthorized)
            ) err-unauthorized)
            (asserts! (not (get is-locked statement)) err-statement-locked)
            
            (ok (map-set witness-statements
                { statement-id: validated-id }
                (merge statement { status: new-status })
            ))
        )
    )
)

(define-public (lock-statement (statement-id uint))
    (let (
        (validated-id statement-id)
    )
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-statement-id validated-id) err-invalid-input)
        (let ((statement (unwrap! (map-get? witness-statements { statement-id: validated-id }) err-not-found)))
            (asserts! (unwrap! (is-verifier-authorized tx-sender) err-unauthorized) err-unauthorized)
            
            (ok (map-set witness-statements
                { statement-id: validated-id }
                (merge statement { is-locked: true })
            ))
        )
    )
)

(define-public (verify-witness (witness principal))
    (begin
        (asserts! (not (var-get contract-paused)) err-invalid-status)
        (asserts! (validate-principal witness) err-invalid-input)
        (let ((cred-data (unwrap! (map-get? witness-credentials { witness: witness }) err-not-found)))
            (asserts! (unwrap! (is-verifier-authorized tx-sender) err-unauthorized) err-unauthorized)
            
            (ok (map-set witness-credentials
                { witness: witness }
                (merge cred-data { is-verified: true })
            ))
        )
    )
)

;; Admin functions

(define-public (authorize-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (validate-principal verifier) err-invalid-input)
        (ok (map-set authorized-verifiers
            { verifier: verifier }
            {
                authorized-at: stacks-block-height,
                authorized-by: contract-owner,
                is-active: true
            }
        ))
    )
)

(define-public (revoke-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (validate-principal verifier) err-invalid-input)
        (let ((verifier-data (unwrap! (map-get? authorized-verifiers { verifier: verifier }) err-not-found)))
            (ok (map-set authorized-verifiers
                { verifier: verifier }
                (merge verifier-data { is-active: false })
            ))
        )
    )
)

(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set contract-paused true)
        (ok true)
    )
)

(define-public (resume-contract)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set contract-paused false)
        (ok true)
    )
)

(define-public (update-case-status (case-id (string-ascii 64)) (new-status (string-ascii 20)))
    (begin
        (asserts! (validate-case-id case-id) err-invalid-input)
        (asserts! (validate-status new-status) err-invalid-input)
        (let ((case-data (unwrap! (map-get? case-statements { case-id: case-id }) err-not-found)))
            (asserts! (unwrap! (is-verifier-authorized tx-sender) err-unauthorized) err-unauthorized)
            (ok (map-set case-statements
                { case-id: case-id }
                (merge case-data { case-status: new-status })
            ))
        )
    )
)