
;; Digital Sandbox Sharing - Equipment coordination and time slot management

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SLOT_UNAVAILABLE (err u101))
(define-constant ERR_INVALID_TIME (err u102))
(define-constant ERR_EQUIPMENT_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_RESERVED (err u104))

;; Equipment registry
(define-map equipment-registry
    { equipment-id: uint }
    {
        name: (string-ascii 50),
        category: (string-ascii 20),
        sanitization-required: bool,
        last-sanitized: uint
    }
)

;; Time slot reservations (block-height based)
(define-map reservations
    { equipment-id: uint, start-block: uint }
    {
        user: principal,
        duration-blocks: uint,
        end-block: uint
    }
)

;; Sanitization schedule
(define-map sanitization-log
    { equipment-id: uint, block-height: uint }
    { sanitized-by: principal, method: (string-ascii 30) }
)

;; Equipment counter
(define-data-var equipment-counter uint u0)

;; Register new playground equipment
(define-public (register-equipment (name (string-ascii 50)) (category (string-ascii 20)) (sanitization-required bool))
    (let ((equipment-id (+ (var-get equipment-counter) u1)))
        (map-set equipment-registry
            { equipment-id: equipment-id }
            {
                name: name,
                category: category,
                sanitization-required: sanitization-required,
                last-sanitized: stacks-block-height
            }
        )
        (var-set equipment-counter equipment-id)
        (ok equipment-id)
    )
)

;; Reserve equipment for time slot
(define-public (reserve-equipment (equipment-id uint) (start-block uint) (duration-blocks uint))
    (let (
        (end-block (+ start-block duration-blocks))
        (current-block stacks-block-height)
    )
        (asserts! (>= start-block current-block) ERR_INVALID_TIME)
        (asserts! (is-some (map-get? equipment-registry { equipment-id: equipment-id })) ERR_EQUIPMENT_NOT_FOUND)
        (asserts! (is-none (get-conflicting-reservation equipment-id start-block end-block)) ERR_SLOT_UNAVAILABLE)

        (map-set reservations
            { equipment-id: equipment-id, start-block: start-block }
            {
                user: tx-sender,
                duration-blocks: duration-blocks,
                end-block: end-block
            }
        )
        (ok true)
    )
)

;; Log equipment sanitization
(define-public (log-sanitization (equipment-id uint) (method (string-ascii 30)))
    (begin
        (asserts! (is-some (map-get? equipment-registry { equipment-id: equipment-id })) ERR_EQUIPMENT_NOT_FOUND)
        (map-set sanitization-log
            { equipment-id: equipment-id, block-height: stacks-block-height }
            { sanitized-by: tx-sender, method: method }
        )
        (map-set equipment-registry
            { equipment-id: equipment-id }
            (merge
                (unwrap-panic (map-get? equipment-registry { equipment-id: equipment-id }))
                { last-sanitized: stacks-block-height }
            )
        )
        (ok true)
    )
)

;; Cancel reservation (only by original user)
(define-public (cancel-reservation (equipment-id uint) (start-block uint))
    (let ((reservation (map-get? reservations { equipment-id: equipment-id, start-block: start-block })))
        (asserts! (is-some reservation) ERR_EQUIPMENT_NOT_FOUND)
        (asserts! (is-eq tx-sender (get user (unwrap-panic reservation))) ERR_UNAUTHORIZED)
        (map-delete reservations { equipment-id: equipment-id, start-block: start-block })
        (ok true)
    )
)

;; Get equipment details
(define-read-only (get-equipment (equipment-id uint))
    (map-get? equipment-registry { equipment-id: equipment-id })
)

;; Get reservation details
(define-read-only (get-reservation (equipment-id uint) (start-block uint))
    (map-get? reservations { equipment-id: equipment-id, start-block: start-block })
)

;; Check if equipment needs sanitization (based on usage patterns)
(define-read-only (needs-sanitization (equipment-id uint))
    (match (map-get? equipment-registry { equipment-id: equipment-id })
        equipment-info (and
            (get sanitization-required equipment-info)
            (> (- stacks-block-height (get last-sanitized equipment-info)) u144) ;; ~24 hours
        )
        false
    )
)

;; Helper: Find conflicting reservations
(define-private (get-conflicting-reservation (equipment-id uint) (start-block uint) (end-block uint))
    (let ((existing-start start-block)) ;; Simplified - in production would iterate through potential conflicts
        (match (map-get? reservations { equipment-id: equipment-id, start-block: existing-start })
            existing-reservation
                (if (or
                    (and (>= start-block existing-start) (< start-block (get end-block existing-reservation)))
                    (and (> end-block existing-start) (<= end-block (get end-block existing-reservation)))
                    (and (< start-block existing-start) (> end-block (get end-block existing-reservation)))
                )
                    (some existing-reservation)
                    none
                )
            none
        )
    )
)
