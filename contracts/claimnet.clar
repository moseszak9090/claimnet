;; ClaimNet - Healthcare Claim Verification DAO
;; One-contract DAO to approve or reject insurance claims.
;; No traits, no cross-contract calls. Clean, minimal, and explicit.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and types
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR_UNAUTHORIZED u100)
(define-constant ERR_ALREADY_BOOTSTRAPPED u101)
(define-constant ERR_NOT_BOOTSTRAPPED u102)
(define-constant ERR_MEMBER_EXISTS u103)
(define-constant ERR_MEMBER_MISSING u104)
(define-constant ERR_MIN_DEPOSIT u105)
(define-constant ERR_DUP_CLAIM u106)
(define-constant ERR_UNKNOWN_CLAIM u107)
(define-constant ERR_ALREADY_VOTED u108)
(define-constant ERR_VOTING_CLOSED u109)
(define-constant ERR_NOT_MEMBER u110)
(define-constant ERR_NOT_SUBMITTER u111)
(define-constant ERR_NOT_FINALIZABLE u112)
(define-constant ERR_ALREADY_FINAL u113)
(define-constant ERR_ALREADY_WITHDRAWN u114)
(define-constant ERR_ZERO_VALUE u115)
(define-constant ERR_BAD_PARAMS u116)
(define-constant ERR_NOT_OPEN u117)
(define-constant ERR_STX_TRANSFER u118)

;; Claim status codes
(define-constant STATUS_SUBMITTED u0)
(define-constant STATUS_APPROVED u1)
(define-constant STATUS_REJECTED u2)
(define-constant STATUS_CANCELED u3)
(define-constant STATUS_SETTLED u4)

(define-constant EVIDENCE_MAX u2000) ;; max chars for evidence strings
(define-constant NOTE_MAX u500)      ;; max chars for reviewer notes

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables (config/state)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var d-bootstrapped bool false)
(define-data-var d-owner principal tx-sender) ;; will be overwritten by bootstrap
(define-data-var d-quorum uint u3)            ;; min number of votes required
(define-data-var d-pass-threshold uint u2)    ;; min number of yes votes required
(define-data-var d-voting-period uint u144)   ;; in blocks, default ~1 day on 10-min blocks
(define-data-var d-min-deposit-ustx uint u0)
(define-data-var d-slash-on-reject bool false)

;; simple treasury accounting (STX held by contract). This is informational.
(define-data-var d-treasury-ustx uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; DAO members: principal -> bool
(define-map m-members { who: principal } { active: bool })

;; Claims by id
(define-map m-claims
  { id: uint }
  {
    submitter: principal,
    status: uint,
evidence: (string-ascii 2000),
    created-at: uint,
    vote-end: uint,
    deposit-ustx: uint,
    yes: uint,
    no: uint,
    finalized: bool,
    withdrawn: bool
  }
)

;; Reviewer notes: optional free-form per voter
(define-map m-notes { id: uint, voter: principal } { note: (string-ascii 500) })

;; Record if an address has voted for a claim
(define-map m-votes { id: uint, voter: principal } { voted: bool })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Internal helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (is-owner (who principal))
  (ok (is-eq who (var-get d-owner))))

(define-read-only (is-bootstrapped)
  (ok (var-get d-bootstrapped)))

(define-read-only (is-member (who principal))
  (match (map-get? m-members { who: who })
    some-rec (ok (get active some-rec))
    (ok false)
  )
)


(define-private (assert (cond bool) (err-code uint))
  (if cond (ok true) (err err-code)))

(define-private (must-owner)
  (assert (is-eq tx-sender (var-get d-owner)) ERR_UNAUTHORIZED)
)

(define-private (must-member (who principal))
  (match (map-get? m-members { who: who })
    rec (if (get active rec) (ok true) (err ERR_NOT_MEMBER))
    (err ERR_NOT_MEMBER)
  )
)

(define-private (exist-claim (id uint))
  (match (map-get? m-claims { id: id })
    some (ok true)
    (err ERR_UNKNOWN_CLAIM)
  )
)

(define-private (claim-open-for-votes (id uint))
  (let (
    (c (unwrap-panic (map-get? m-claims { id: id })))
  )
    (if (and (is-eq (get finalized c) false)
             (is-eq (get status c) STATUS_SUBMITTED))
        (ok true)
        (err ERR_VOTING_CLOSED)
    )
  )
)

(define-read-only (get-config)
  {
    owner: (var-get d-owner),
    bootstrapped: (var-get d-bootstrapped),
    quorum: (var-get d-quorum),
    pass-threshold: (var-get d-pass-threshold),
    voting-period: (var-get d-voting-period),
    min-deposit-ustx: (var-get d-min-deposit-ustx),
    slash-on-reject: (var-get d-slash-on-reject),
    treasury-ustx: (var-get d-treasury-ustx)
  }
)

(define-read-only (get-claim (id uint))
  (default-to
    { submitter: tx-sender,
      status: u999,
      evidence: "",
      created-at: u0,
      vote-end: u0,
      deposit-ustx: u0,
      yes: u0,
      no: u0,
      finalized: false,
      withdrawn: false
    }
    (map-get? m-claims { id: id })
  )
)

(define-read-only (has-voted (id uint) (voter principal))
  (match (map-get? m-votes { id: id, voter: voter })
    v (ok (get voted v))
    (ok false)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Administrative entrypoints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (bootstrap (owner principal)
                          (quorum uint)
                          (pass-threshold uint)
                          (voting-period uint)
                          (min-deposit-ustx uint)
                          (slash-on-reject bool))
(begin
    (try! (assert (not (var-get d-bootstrapped)) ERR_ALREADY_BOOTSTRAPPED))
    (try! (assert (> quorum u0) ERR_BAD_PARAMS))
    (try! (assert (> pass-threshold u0) ERR_BAD_PARAMS))
    (try! (assert (>= pass-threshold u1) ERR_BAD_PARAMS))
    (try! (assert (>= voting-period u1) ERR_BAD_PARAMS))
    (var-set d-owner owner)
    (var-set d-quorum quorum)
    (var-set d-pass-threshold pass-threshold)
    (var-set d-voting-period voting-period)
    (var-set d-min-deposit-ustx min-deposit-ustx)
    (var-set d-slash-on-reject slash-on-reject)
    (var-set d-bootstrapped true)
    (print { event: "bootstrapped", who: tx-sender })
    (ok true)
  )
)

(define-public (set-quorum (value uint))
(begin
    (try! (must-owner))
    (try! (assert (> value u0) ERR_BAD_PARAMS))
    (var-set d-quorum value)
    (print { event: "set-quorum", value: value })
    (ok value)
  )
)

(define-public (set-pass-threshold (value uint))
(begin
    (try! (must-owner))
    (try! (assert (> value u0) ERR_BAD_PARAMS))
    (var-set d-pass-threshold value)
    (print { event: "set-pass-threshold", value: value })
    (ok value)
  )
)

(define-public (set-voting-period (value uint))
(begin
    (try! (must-owner))
    (try! (assert (> value u0) ERR_BAD_PARAMS))
    (var-set d-voting-period value)
    (print { event: "set-voting-period", value: value })
    (ok value)
  )
)

(define-public (set-min-deposit (value uint))
(begin
    (try! (must-owner))
    (var-set d-min-deposit-ustx value)
    (print { event: "set-min-deposit", value: value })
    (ok value)
  )
)

(define-public (set-slash-on-reject (value bool))
(begin
    (try! (must-owner))
    (var-set d-slash-on-reject value)
    (print { event: "set-slash-on-reject", value: value })
    (ok value)
  )
)

(define-public (add-member (who principal))
(begin
    (try! (must-owner))
(match (map-get? m-members { who: who })
      rec (if (get active rec) (err ERR_MEMBER_EXISTS)
                (begin (map-set m-members { who: who } { active: true })
                       (print { event: "member-reactivated", who: who })
                       (ok true)))
      (begin (map-set m-members { who: who } { active: true })
                  (print { event: "member-added", who: who })
                  (ok true))
    )
  )
)

(define-public (remove-member (who principal))
(begin
    (try! (must-owner))
(match (map-get? m-members { who: who })
      rec (begin (map-set m-members { who: who } { active: false })
                 (print { event: "member-removed", who: who })
                 (ok true))
      (err ERR_MEMBER_MISSING)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Claim lifecycle
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (open-claim (id uint)
                           (evidence (string-ascii 2000))
                           (deposit-ustx uint))
(begin
    (try! (assert (var-get d-bootstrapped) ERR_NOT_BOOTSTRAPPED))
    (try! (must-member tx-sender))
(match (map-get? m-claims { id: id })
      some (err ERR_DUP_CLAIM)
      (begin
              (try! (assert (>= deposit-ustx (var-get d-min-deposit-ustx)) ERR_MIN_DEPOSIT))
              ;; move deposit into contract treasury
(try! (if (> deposit-ustx u0)
                  (match (stx-transfer? deposit-ustx tx-sender (as-contract tx-sender))
                    transfer-ok (ok true)
                    transfer-err (err ERR_STX_TRANSFER))
                  (ok true)))
              (map-set m-claims { id: id }
                {
                  submitter: tx-sender,
                  status: STATUS_SUBMITTED,
                  evidence: evidence,
                  created-at: u0,
                  vote-end: (var-get d-voting-period),
                  deposit-ustx: deposit-ustx,
                  yes: u0,
                  no: u0,
                  finalized: false,
                  withdrawn: false
                }
              )
              (var-set d-treasury-ustx (+ (var-get d-treasury-ustx) deposit-ustx))
              (print { event: "claim-opened", id: id, submitter: tx-sender })
              (ok id)
            ))
  )
)

(define-public (cancel-claim (id uint))
  (let ((c (unwrap! (map-get? m-claims { id: id }) (err ERR_UNKNOWN_CLAIM))))
(begin
      (try! (assert (is-eq (get submitter c) tx-sender) ERR_NOT_SUBMITTER))
      (try! (assert (is-eq (get finalized c) false) ERR_ALREADY_FINAL))
      (try! (assert (is-eq (get status c) STATUS_SUBMITTED) ERR_NOT_OPEN))
      (map-set m-claims { id: id } (merge c { status: STATUS_CANCELED, finalized: true }))
      (print { event: "claim-canceled", id: id, who: tx-sender })
      (ok true)
    )
  )
)

(define-public (vote-approve (id uint) (note (optional (string-ascii 500))))
(begin
    (try! (must-member tx-sender))
    (try! (exist-claim id))
    (try! (claim-open-for-votes id))
    (match (map-get? m-votes { id: id, voter: tx-sender })
      seen (err ERR_ALREADY_VOTED)
      (let ((c (unwrap-panic (map-get? m-claims { id: id }))))
             (map-set m-claims { id: id }
               (merge c { yes: (+ (get yes c) u1) }))
             (map-set m-votes { id: id, voter: tx-sender } { voted: true })
             (match note n (begin (map-set m-notes { id: id, voter: tx-sender } { note: n }) true) false)
             (print { event: "vote", id: id, voter: tx-sender, vote: "yes" })
             (ok true)))
  )
)

(define-public (vote-reject (id uint) (note (optional (string-ascii 500))))
(begin
    (try! (must-member tx-sender))
    (try! (exist-claim id))
    (try! (claim-open-for-votes id))
    (match (map-get? m-votes { id: id, voter: tx-sender })
      seen (err ERR_ALREADY_VOTED)
      (let ((c (unwrap-panic (map-get? m-claims { id: id }))))
             (map-set m-claims { id: id }
               (merge c { no: (+ (get no c) u1) }))
             (map-set m-votes { id: id, voter: tx-sender } { voted: true })
             (match note n (begin (map-set m-notes { id: id, voter: tx-sender } { note: n }) true) false)
             (print { event: "vote", id: id, voter: tx-sender, vote: "no" })
             (ok true)))
  )
)

(define-read-only (tally (id uint))
  (let ((c (unwrap! (map-get? m-claims { id: id }) (err ERR_UNKNOWN_CLAIM))))
    (ok { yes: (get yes c), no: (get no c) })
  )
)

(define-public (finalize (id uint))
  (let ((c (unwrap! (map-get? m-claims { id: id }) (err ERR_UNKNOWN_CLAIM))))
(begin
      (try! (assert (is-eq (get finalized c) false) ERR_ALREADY_FINAL))
      (let ((total (+ (get yes c) (get no c)))
            (quorum (var-get d-quorum))
            (pass (var-get d-pass-threshold)))
        (if (and (>= total quorum) (>= (get yes c) pass))
            (begin
              (map-set m-claims { id: id } (merge c { status: STATUS_APPROVED, finalized: true }))
              (print { event: "finalized", id: id, result: "approved" })
              (ok STATUS_APPROVED)
            )
            (begin
              (map-set m-claims { id: id } (merge c { status: STATUS_REJECTED, finalized: true }))
              (print { event: "finalized", id: id, result: "rejected" })
              (ok STATUS_REJECTED)
            )
        )
      )
    )
  )
)

(define-public (withdraw-deposit (id uint) (to principal))
  (let ((c (unwrap! (map-get? m-claims { id: id }) (err ERR_UNKNOWN_CLAIM))))
(begin
      (try! (assert (is-eq (get submitter c) tx-sender) ERR_NOT_SUBMITTER))
      (try! (assert (is-eq (get withdrawn c) false) ERR_ALREADY_WITHDRAWN))
      (let ((amount (get deposit-ustx c)))
(if (is-eq amount u0)
            (err ERR_ZERO_VALUE)
            (let ((approved (is-eq (get status c) STATUS_APPROVED))
                  (rejected (is-eq (get status c) STATUS_REJECTED))
                  (canceled (is-eq (get status c) STATUS_CANCELED)))
              (try! (assert (or approved canceled rejected) ERR_NOT_FINALIZABLE))
              (if (and rejected (var-get d-slash-on-reject))
                  (begin ;; deposit stays in treasury
                    (map-set m-claims { id: id } (merge c { withdrawn: true }))
                    (print { event: "deposit-slashed", id: id, amount: amount })
                    (ok u0)
                  )
                  (begin ;; refund deposit
(match (as-contract (stx-transfer? amount (as-contract tx-sender) to))
                      refund-ok (begin
                                (var-set d-treasury-ustx (- (var-get d-treasury-ustx) amount))
                                (map-set m-claims { id: id } (merge c { withdrawn: true }))
                                (print { event: "deposit-refunded", id: id, to: to, amount: amount })
                                (ok amount))
                      refund-err (err ERR_STX_TRANSFER)
                    )
                  )
              )
            )
        )
      )
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only discovery helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (is-claim-final (id uint))
  (let ((c (unwrap! (map-get? m-claims { id: id }) (err ERR_UNKNOWN_CLAIM))))
    (ok (get finalized c))
  )
)

(define-read-only (get-member (who principal))
  (default-to { active: false } (map-get? m-members { who: who }))
)

(define-read-only (get-note (id uint) (voter principal))
  (default-to { note: "" } (map-get? m-notes { id: id, voter: voter }))
)

(define-read-only (claim-status (id uint))
  (let ((c (unwrap! (map-get? m-claims { id: id }) (err ERR_UNKNOWN_CLAIM))))
    (ok (get status c))
  )
)

(define-read-only (time-remaining (id uint))
  (ok u0)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of file
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
