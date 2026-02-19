;; HelpDAO - Emergency Community Response Funding
;; Single-contract DAO without traits or cross-contract calls.
;; Members contribute STX, create proposals, vote, and execute payouts.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants (errors and limits)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-PAUSED u100)
(define-constant ERR-NOT-MEMBER u101)
(define-constant ERR-AMOUNT-TOO-LOW u102)
(define-constant ERR-PROPOSAL-NOT-FOUND u103)
(define-constant ERR-ALREADY-VOTED u104)
(define-constant ERR-VOTING-CLOSED u105)
(define-constant ERR-NOT-PROPOSER u106)
(define-constant ERR-ALREADY-CLOSED u107)
(define-constant ERR-NOT-ADMIN u108)
(define-constant ERR-NOT-PASSED u109)
(define-constant ERR-ALREADY-EXECUTED u110)
(define-constant ERR-INSUFFICIENT-TREASURY u111)
(define-constant ERR-CANCELLED u112)
(define-constant ERR-NOT-OPEN u113)

;; String length caps
(define-constant TITLE-MAX u64)
(define-constant DESC-MAX u256)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The deploying principal is the initial admin
(define-data-var admin principal tx-sender)

;; Emergency pause switch
(define-data-var paused bool false)

;; DAO governance parameters
(define-data-var min-contribution uint u100000)         ;; 0.0001 STX (in uSTX)
(define-data-var quorum-percent uint u20)               ;; percent of total stake that must vote
(define-data-var pass-percent uint u60)                 ;; percent of votes that must be yes
(define-data-var vote-period uint u144)                 ;; blocks the vote remains open

;; Accounting and ids
(define-data-var next-proposal-id uint u1)
(define-data-var total-stake uint u0)
(define-data-var total-members uint u0)
(define-data-var treasury uint u0)                      ;; tracked in uSTX
(define-data-var epoch uint u0)                          ;; logical time (ticks on mutations)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Members by principal
(define-map members principal
  {
    stake: uint,
    joined-at: uint
  }
)

;; Proposals by id
(define-map proposals uint
  {
    proposer: principal,
    title: (string-ascii 64),
    description: (string-utf8 256),
    recipient: principal,
    amount: uint,
    start-height: uint,
    end-height: uint,
    yes: uint,
    no: uint,
    passed: bool,
    executed: bool,
    cancelled: bool,
    emergency: bool
  }
)

;; Votes by (proposal-id, voter)
(define-map votes { id: uint, voter: principal }
  {
    weight: uint,
    choice: bool,
    height: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (contract-principal)
  ;; Returns the contract principal as a value
  (as-contract tx-sender)
)

(define-read-only (is-admin (who principal))
  (is-eq who (var-get admin))
)

(define-read-only (get-params)
  {
    min-contribution: (var-get min-contribution),
    quorum-percent: (var-get quorum-percent),
    pass-percent: (var-get pass-percent),
    vote-period: (var-get vote-period)
  }
)

(define-read-only (get-stats)
  {
    next-proposal-id: (var-get next-proposal-id),
    total-stake: (var-get total-stake),
    total-members: (var-get total-members),
    treasury: (var-get treasury),
    paused: (var-get paused)
  }
)

(define-read-only (get-member (who principal))
  (map-get? members who)
)

(define-read-only (get-proposal (id uint))
  (map-get? proposals id)
)

(define-read-only (get-vote (id uint) (who principal))
  (map-get? votes { id: id, voter: who })
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers (assertions)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (ensure-not-paused)
  (if (var-get paused)
      (err ERR-PAUSED)
      (ok true)))

(define-private (assert-admin)
  (if (is-eq tx-sender (var-get admin))
      (ok true)
      (err ERR-NOT-ADMIN)))

(define-private (assert-member (who principal))
  (match (map-get? members who)
    m (ok true)
    (err ERR-NOT-MEMBER)))

(define-private (proposal-open? (p { proposer: principal, title: (string-ascii 64), description: (string-utf8 256), recipient: principal, amount: uint, start-height: uint, end-height: uint, yes: uint, no: uint, passed: bool, executed: bool, cancelled: bool, emergency: bool }))
  (and (not (get cancelled p))
       (not (get executed p))
       (>= (get end-height p) (var-get epoch))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Contribute STX to the DAO and gain/augment membership stake.
(define-public (contribute (amount uint))
  (begin
    (try! (ensure-not-paused))
    (var-set epoch (+ (var-get epoch) u1))
    (if (< amount (var-get min-contribution))
        (err ERR-AMOUNT-TOO-LOW)
        (match (stx-transfer? amount tx-sender (contract-principal))
          ok-transfer
          (begin
            (match (map-get? members tx-sender)
              m
              (let (
                    (new-stake (+ (get stake m) amount))
                   )
                (map-set members tx-sender { stake: new-stake, joined-at: (get joined-at m) })
                (var-set total-stake (+ (var-get total-stake) amount))
                (var-set treasury (+ (var-get treasury) amount))
                (ok new-stake)
              )
              (begin
(map-set members tx-sender { stake: amount, joined-at: (var-get epoch) })
                (var-set total-stake (+ (var-get total-stake) amount))
                (var-set total-members (+ (var-get total-members) u1))
                (var-set treasury (+ (var-get treasury) amount))
                (ok amount)
              )
            )
          )
          err-code (err err-code)
        )
    )
  )
)

;; Create a new emergency payout proposal.
(define-public (create-proposal
    (title (string-ascii 64))
    (description (string-utf8 256))
    (recipient principal)
    (amount uint)
    (emergency bool)
  )
  (begin
    (try! (ensure-not-paused))
    (var-set epoch (+ (var-get epoch) u1))
    (try! (assert-member tx-sender))
    (if (> amount (var-get treasury))
        (err ERR-INSUFFICIENT-TREASURY)
        (let (
              (pid (var-get next-proposal-id))
              (start (var-get epoch))
              (end (+ (var-get epoch) (var-get vote-period)))
            )
          (map-set proposals pid {
            proposer: tx-sender,
            title: title,
            description: description,
            recipient: recipient,
            amount: amount,
            start-height: start,
            end-height: end,
            yes: u0,
            no: u0,
            passed: false,
            executed: false,
            cancelled: false,
            emergency: emergency
          })
          (var-set next-proposal-id (+ pid u1))
          (ok pid)
        )
    )
  )
)

;; Vote on a proposal (choice = true for YES, false for NO); weight = current stake.
(define-public (vote (id uint) (choice bool))
  (begin
    (try! (ensure-not-paused))
    (var-set epoch (+ (var-get epoch) u1))
    (try! (assert-member tx-sender))
    (match (map-get? proposals id)
      p
      (if (or (get cancelled p) (get executed p))
          (err ERR-ALREADY-CLOSED)
          (if (> (var-get epoch) (get end-height p))
              (err ERR-VOTING-CLOSED)
              (match (map-get? votes { id: id, voter: tx-sender })
                v (err ERR-ALREADY-VOTED)
                (match (map-get? members tx-sender)
                  m
                  (let (
                        (w (get stake m))
                        (new-yes (if choice (+ (get yes p) w) (get yes p)))
                        (new-no (if choice (get no p) (+ (get no p) w)))
                      )
                    (map-set votes { id: id, voter: tx-sender } { weight: w, choice: choice, height: (var-get epoch) })
                    (map-set proposals id {
                      proposer: (get proposer p),
                      title: (get title p),
                      description: (get description p),
                      recipient: (get recipient p),
                      amount: (get amount p),
                      start-height: (get start-height p),
                      end-height: (get end-height p),
                      yes: new-yes,
                      no: new-no,
                      passed: (get passed p),
                      executed: (get executed p),
                      cancelled: (get cancelled p),
                      emergency: (get emergency p)
                    })
                    (ok w)
                  )
                  (err ERR-NOT-MEMBER)
                )
              )
          )
      )
      (err ERR-PROPOSAL-NOT-FOUND)
    )
  )
)

;; Finalize a proposal after voting ends; sets passed based on quorum/approval.
(define-public (finalize (id uint))
  (begin
    (try! (ensure-not-paused))
    (var-set epoch (+ (var-get epoch) u1))
    (match (map-get? proposals id)
      p
      (if (or (get cancelled p) (get executed p))
          (err ERR-ALREADY-CLOSED)
          (if (> (get end-height p) (var-get epoch))
              (err ERR-NOT-OPEN)
              (let (
                    (participation (+ (get yes p) (get no p)))
                    (required-quorum (/ (* (var-get total-stake) (var-get quorum-percent)) u100))
                    (yes100 (* (get yes p) u100))
                    (needed (* participation (var-get pass-percent)))
                    (has-quorum (>= participation required-quorum))
                    (has-approval (>= yes100 needed))
                    (pass (and has-quorum has-approval))
                  )
                (map-set proposals id {
                  proposer: (get proposer p),
                  title: (get title p),
                  description: (get description p),
                  recipient: (get recipient p),
                  amount: (get amount p),
                  start-height: (get start-height p),
                  end-height: (get end-height p),
                  yes: (get yes p),
                  no: (get no p),
                  passed: pass,
                  executed: (get executed p),
                  cancelled: (get cancelled p),
                  emergency: (get emergency p)
                })
                (ok pass)
              )
          )
      )
      (err ERR-PROPOSAL-NOT-FOUND)
    )
  )
)

;; Execute payout if the proposal passed and has not been executed.
(define-public (execute-payout (id uint))
  (begin
    (try! (ensure-not-paused))
    (var-set epoch (+ (var-get epoch) u1))
    (match (map-get? proposals id)
      p
      (if (get cancelled p)
          (err ERR-CANCELLED)
          (if (not (get passed p))
              (err ERR-NOT-PASSED)
              (if (get executed p)
                  (err ERR-ALREADY-EXECUTED)
                  (if (< (var-get treasury) (get amount p))
                      (err ERR-INSUFFICIENT-TREASURY)
                      (as-contract
                        (match (stx-transfer? (get amount p) tx-sender (get recipient p))
                          ok-tx
                          (begin
                            (var-set treasury (- (var-get treasury) (get amount p)))
                            (map-set proposals id {
                              proposer: (get proposer p),
                              title: (get title p),
                              description: (get description p),
                              recipient: (get recipient p),
                              amount: (get amount p),
                              start-height: (get start-height p),
                              end-height: (get end-height p),
                              yes: (get yes p),
                              no: (get no p),
                              passed: (get passed p),
                              executed: true,
                              cancelled: (get cancelled p),
                              emergency: (get emergency p)
                            })
                            (ok true)
                          )
                          err-code (err err-code)
                        )
                      )
                  )
              )
          )
      )
      (err ERR-PROPOSAL-NOT-FOUND)
    )
  )
)

;; Cancel a proposal (proposer or admin) before it ends.
(define-public (cancel (id uint))
  (begin
    (try! (ensure-not-paused))
    (var-set epoch (+ (var-get epoch) u1))
    (match (map-get? proposals id)
      p
      (if (or (get cancelled p) (get executed p))
          (err ERR-ALREADY-CLOSED)
          (if (<= (get end-height p) (var-get epoch))
              (err ERR-VOTING-CLOSED)
              (if (or (is-eq tx-sender (get proposer p)) (is-eq tx-sender (var-get admin)))
                  (begin
                    (map-set proposals id {
                      proposer: (get proposer p),
                      title: (get title p),
                      description: (get description p),
                      recipient: (get recipient p),
                      amount: (get amount p),
                      start-height: (get start-height p),
                      end-height: (get end-height p),
                      yes: (get yes p),
                      no: (get no p),
                      passed: (get passed p),
                      executed: (get executed p),
                      cancelled: true,
                      emergency: (get emergency p)
                    })
                    (ok true)
                  )
                  (err ERR-NOT-PROPOSER)
              )
          )
      )
      (err ERR-PROPOSAL-NOT-FOUND)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-admin (new-admin principal))
  (begin
    (try! (assert-admin))
    (var-set admin new-admin)
    (ok true)
  )
)

(define-public (set-params (new-min uint) (new-quorum uint) (new-pass uint) (new-period uint))
  (begin
    (try! (assert-admin))
    (var-set min-contribution new-min)
    (var-set quorum-percent new-quorum)
    (var-set pass-percent new-pass)
    (var-set vote-period new-period)
    (ok true)
  )
)

(define-public (pause)
  (begin
    (try! (assert-admin))
    (var-set paused true)
    (ok true)
  )
)

(define-public (unpause)
  (begin
    (try! (assert-admin))
    (var-set paused false)
    (ok true)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Convenience read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (is-member (who principal))
  (is-some (map-get? members who))
)

(define-read-only (proposal-open (id uint))
  (match (map-get? proposals id)
    p (proposal-open? p)
    false)
)

(define-read-only (proposal-result (id uint))
  (match (map-get? proposals id)
    p {
        yes: (get yes p),
        no: (get no p),
        passed: (get passed p),
        executed: (get executed p),
        cancelled: (get cancelled p)
      }
    {
        yes: u0,
        no: u0,
        passed: false,
        executed: false,
        cancelled: false
      })
)
