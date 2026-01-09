;; FlowDAO: On-Chain Water Distribution and Irrigation Rotation
;; Single-contract implementation - no traits, no cross-contract calls

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants / Errors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR_UNAUTHORIZED u100)
(define-constant ERR_ALREADY_MEMBER u101)
(define-constant ERR_NOT_MEMBER u102)
(define-constant ERR_INACTIVE_MEMBER u103)
(define-constant ERR_NO_SLOTS u104)
(define-constant ERR_INVALID_SLOT u105)
(define-constant ERR_SLOT_INACTIVE u106)
(define-constant ERR_ASSIGN_NEEDS_MEMBER u107)
(define-constant ERR_ROTATION_DISABLED u108)
(define-constant ERR_TOO_EARLY u109)
(define-constant ERR_ALREADY_VOTED u110)
(define-constant ERR_INVALID_PROPOSAL u111)
(define-constant ERR_PROPOSAL_ACTIVE u112)
(define-constant ERR_PROPOSAL_EXECUTED u113)
(define-constant ERR_ZERO_AMOUNT u114)
(define-constant ERR_INSUFFICIENT_STAKE u115)

(define-constant KIND_UPDATE_DURATION u1) ;; proposal kind

(define-constant DEFAULT_VOTING_WINDOW u1000) ;; blocks

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-data-var admin principal tx-sender)
(define-data-var member-count uint u0)
(define-data-var slot-count uint u0)
(define-data-var proposal-count uint u0)
(define-data-var current-slot uint u0)                 ;; u0 means "none yet"
(define-data-var slot-start-height uint u0)            ;; when current slot began
(define-data-var default-slot-duration uint u600)      ;; blocks
(define-data-var rotation-enabled bool true)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-map farmers
  { who: principal }
  { id: uint,
    name: (string-ascii 32),
    active: bool,
    joined: uint,
    stake: uint })

(define-map slots
  { id: uint }
  { assigned: (optional principal),
    duration: uint,
    next: uint,
    active: bool,
    created-by: principal })

(define-map proposals
  { id: uint }
  { kind: uint,
    slot-id: uint,
    new-duration: uint,
    proposer: principal,
    memo: (string-ascii 64),
    start: uint,
    end: uint,
    yes: uint,
    no: uint,
    executed: bool })

(define-map votes
  { pid: uint, who: principal }
  { voted: bool })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-admin)
  (ok (var-get admin)))

(define-private (is-admin (who principal))
  (is-eq who (var-get admin)))

(define-private (assert-admin)
  (if (is-eq tx-sender (var-get admin))
      (ok true)
      (err ERR_UNAUTHORIZED)))

(define-read-only (is-member (who principal))
  (match (map-get? farmers { who: who })
    some-rec (ok (get active some-rec))
    (ok false)))

(define-read-only (get-farmer (who principal))
  (ok (map-get? farmers { who: who })))

(define-read-only (get-slot (slot-id uint))
  (ok (map-get? slots { id: slot-id })))

(define-read-only (get-proposal (pid uint))
  (ok (map-get? proposals { id: pid })))

(define-read-only (get-current-slot)
  (ok { current: (var-get current-slot)
       ,started: (var-get slot-start-height) }))

(define-read-only (get-default-slot-duration)
  (ok (var-get default-slot-duration)))

(define-read-only (get-rotation-enabled)
  (ok (var-get rotation-enabled)))

(define-read-only (get-stake (who principal))
  (match (map-get? farmers { who: who })
    r (ok (get stake r))
    (ok u0)))

(define-read-only (get-counts)
  (ok { members: (var-get member-count)
      , slots: (var-get slot-count)
      , proposals: (var-get proposal-count) }))

(define-read-only (get-rotation-status)
  (let
    (
      (cid (var-get current-slot))
      (start (var-get slot-start-height))
    )
    (match (map-get? slots { id: cid })
      s
      (let ((dur (get duration s)))
        (ok { current: cid,
              started: start,
              duration: dur,
              can-rotate: true }))
      (ok { current: u0, started: u0, duration: u0, can-rotate: false }))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Membership
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (set-admin (new-admin principal))
  (if (is-eq tx-sender (var-get admin))
      (begin (var-set admin new-admin) (ok true))
      (err ERR_UNAUTHORIZED)))

(define-public (register-farmer (id-hint uint) (name (string-ascii 32)))
  (if (is-some (map-get? farmers { who: tx-sender }))
      (err ERR_ALREADY_MEMBER)
      (begin
        (var-set member-count (+ u1 (var-get member-count)))
        (map-set farmers { who: tx-sender }
          { id: (if (> id-hint u0) id-hint (var-get member-count)),
            name: name,
            active: true,
            joined: (var-get member-count),
            stake: u0 })
        (ok (var-get member-count)))))

(define-public (deactivate-farmer (who principal))
  (if (is-eq tx-sender (var-get admin))
      (match (map-get? farmers { who: who })
        r (begin (map-set farmers { who: who } (merge r { active: false })) (ok true))
        (err ERR_NOT_MEMBER))
      (err ERR_UNAUTHORIZED)))

(define-public (reactivate-farmer (who principal))
  (if (is-eq tx-sender (var-get admin))
      (match (map-get? farmers { who: who })
        r (begin (map-set farmers { who: who } (merge r { active: true })) (ok true))
        (err ERR_NOT_MEMBER))
      (err ERR_UNAUTHORIZED)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Staking (STX)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (stake (amount uint))
  (if (<= amount u0)
      (err ERR_ZERO_AMOUNT)
      (match (map-get? farmers { who: tx-sender })
        r
        (if (not (get active r))
            (err ERR_INACTIVE_MEMBER)
            (match (stx-transfer? amount tx-sender (as-contract tx-sender))
              result
              (begin
                (map-set farmers { who: tx-sender }
                  (merge r { stake: (+ (get stake r) amount) }))
                (ok result))
              err (err err)))
        (err ERR_NOT_MEMBER))))

(define-public (unstake (amount uint))
  (if (<= amount u0)
      (err ERR_ZERO_AMOUNT)
      (match (map-get? farmers { who: tx-sender })
        r
        (let ((st (get stake r)))
          (if (< st amount)
              (err ERR_INSUFFICIENT_STAKE)
              (begin
                (map-set farmers { who: tx-sender } (merge r { stake: (- st amount) }))
                (as-contract (stx-transfer? amount tx-sender tx-sender)))))
        (err ERR_NOT_MEMBER))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Slots & Rotation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (set-default-slot-duration (dur uint))
  (if (is-eq tx-sender (var-get admin))
      (begin (var-set default-slot-duration (if (> dur u0) dur u1)) (ok true))
      (err ERR_UNAUTHORIZED)))

(define-public (enable-rotation (on bool))
  (if (is-eq tx-sender (var-get admin))
      (begin (var-set rotation-enabled on) (ok true))
      (err ERR_UNAUTHORIZED)))

(define-public (create-slot (duration uint))
  (if (is-eq tx-sender (var-get admin))
      (let ((dur (if (> duration u0) duration (var-get default-slot-duration))))
        (begin
          (var-set slot-count (+ u1 (var-get slot-count)))
          (let ((new-id (var-get slot-count)))
            (let ((first-id u1) (has-any (> new-id u1)))
              (begin
                (if has-any
                    (let ((prev (- new-id u1)))
                      (match (map-get? slots { id: prev })
                        s (begin (map-set slots { id: prev } (merge s { next: new-id })) true)
                        true))
                    true)
                (map-set slots { id: new-id }
                  { assigned: none,
                    duration: dur,
                    next: (if has-any first-id new-id),
                    active: true,
                    created-by: tx-sender })
                (if (is-eq new-id u1)
                    (begin
                      (var-set current-slot u1)
                      (var-set slot-start-height u0)
                      (ok new-id))
                    (ok new-id)))))))
      (err ERR_UNAUTHORIZED)))

(define-public (set-slot-next (slot-id uint) (next-id uint))
  (if (is-eq tx-sender (var-get admin))
      (match (map-get? slots { id: slot-id })
        s (begin (map-set slots { id: slot-id } (merge s { next: next-id })) (ok true))
        (err ERR_INVALID_SLOT))
      (err ERR_UNAUTHORIZED)))

(define-public (set-slot-duration (slot-id uint) (dur uint))
  (if (is-eq tx-sender (var-get admin))
      (match (map-get? slots { id: slot-id })
        s (begin (map-set slots { id: slot-id } (merge s { duration: (if (> dur u0) dur u1) })) (ok true))
        (err ERR_INVALID_SLOT))
      (err ERR_UNAUTHORIZED)))

(define-public (set-slot-active (slot-id uint) (on bool))
  (if (is-eq tx-sender (var-get admin))
      (match (map-get? slots { id: slot-id })
        s (begin (map-set slots { id: slot-id } (merge s { active: on })) (ok on))
        (err ERR_INVALID_SLOT))
      (err ERR_UNAUTHORIZED)))

(define-public (assign-slot (slot-id uint) (who principal))
  (if (is-eq tx-sender (var-get admin))
      (match (map-get? farmers { who: who })
        r
        (if (not (get active r))
            (err ERR_INACTIVE_MEMBER)
            (match (map-get? slots { id: slot-id })
              s (if (not (get active s))
                    (err ERR_SLOT_INACTIVE)
                    (begin (map-set slots { id: slot-id } (merge s { assigned: (some who) })) (ok true)))
              (err ERR_INVALID_SLOT)))
        (err ERR_ASSIGN_NEEDS_MEMBER))
      (err ERR_UNAUTHORIZED)))

(define-public (rotate-now)
  (if (not (var-get rotation-enabled))
      (err ERR_ROTATION_DISABLED)
      (let ((cid (var-get current-slot)))
        (if (<= cid u0)
            (err ERR_NO_SLOTS)
            (match (map-get? slots { id: cid })
              s (begin
                  (var-set current-slot (get next s))
                  (var-set slot-start-height u0)
                  (ok (var-get current-slot)))
              (err ERR_INVALID_SLOT))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Governance (simple, stake-weighted by uSTX)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (propose-update-duration (slot-id uint) (new-duration uint) (memo (string-ascii 64)))
  (let ((st (match (map-get? farmers { who: tx-sender }) r (get stake r) u0)))
    (if (<= st u0)
        (err ERR_INSUFFICIENT_STAKE)
        (begin
          (var-set proposal-count (+ u1 (var-get proposal-count)))
          (let ((pid (var-get proposal-count)))
            (map-set proposals { id: pid }
              { kind: KIND_UPDATE_DURATION,
                slot-id: slot-id,
                new-duration: new-duration,
                proposer: tx-sender,
                memo: memo,
                start: (var-get proposal-count),
                end: (+ (var-get proposal-count) DEFAULT_VOTING_WINDOW),
                yes: u0,
                no: u0,
                executed: false })
            (ok pid))))))

(define-public (vote (pid uint) (approve bool))
  (match (map-get? farmers { who: tx-sender })
    r
    (if (not (get active r))
        (err ERR_INACTIVE_MEMBER)
        (if (<= (get stake r) u0)
            (err ERR_INSUFFICIENT_STAKE)
            (match (map-get? proposals { id: pid })
              p (if (get executed p)
                    (err ERR_PROPOSAL_EXECUTED)
                    (if (is-some (map-get? votes { pid: pid, who: tx-sender }))
                        (err ERR_ALREADY_VOTED)
                        (begin
                          (map-set votes { pid: pid, who: tx-sender } { voted: true })
                          (let ((w (get stake r)))
                            (if approve
                                (map-set proposals { id: pid } (merge p { yes: (+ (get yes p) w) }))
                                (map-set proposals { id: pid } (merge p { no: (+ (get no p) w) })))
                            (ok w)))))
              (err ERR_INVALID_PROPOSAL))))
    (err ERR_NOT_MEMBER)))

(define-public (finalize-proposal (pid uint))
  (match (map-get? proposals { id: pid })
    p
    (if (get executed p)
        (err ERR_PROPOSAL_EXECUTED)
        (let ((yes (get yes p)) (no (get no p)))
          (if (> yes no)
              (begin
                (if (is-eq (get kind p) KIND_UPDATE_DURATION)
                    (match (map-get? slots { id: (get slot-id p) })
                      s (begin (map-set slots { id: (get slot-id p) } (merge s { duration: (if (> (get new-duration p) u0) (get new-duration p) u1) })) true)
                      false)
                    true)
                (map-set proposals { id: pid } (merge p { executed: true }))
                (ok yes))
              (begin
                (map-set proposals { id: pid } (merge p { executed: true }))
                (ok no)))) )
    (err ERR_INVALID_PROPOSAL)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Views / Convenience
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (who-has-slot (slot-id uint))
  (match (map-get? slots { id: slot-id })
    s (ok (get assigned s))
    (err ERR_INVALID_SLOT)))

(define-read-only (next-of (slot-id uint))
  (match (map-get? slots { id: slot-id })
    s (ok (get next s))
    (err ERR_INVALID_SLOT)))

(define-read-only (slot-info (slot-id uint))
  (match (map-get? slots { id: slot-id })
    s (ok { assigned: (get assigned s), duration: (get duration s), next: (get next s), active: (get active s) })
    (err ERR_INVALID_SLOT)))

(define-read-only (member-info (who principal))
  (match (map-get? farmers { who: who })
    r (ok { id: (get id r), name: (get name r), active: (get active r), joined: (get joined r), stake: (get stake r) })
    (err ERR_NOT_MEMBER)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
