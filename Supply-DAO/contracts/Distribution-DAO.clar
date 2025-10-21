;; Logistics DAO Governance Contract
;; A decentralized autonomous organization for managing logistics operations

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-member (err u101))
(define-constant err-already-member (err u102))
(define-constant err-invalid-proposal (err u103))
(define-constant err-already-voted (err u104))
(define-constant err-proposal-expired (err u105))
(define-constant err-proposal-not-ended (err u106))
(define-constant err-insufficient-votes (err u107))
(define-constant err-proposal-not-passed (err u108))
(define-constant err-already-executed (err u109))
(define-constant err-invalid-amount (err u110))
(define-constant err-invalid-duration (err u111))
(define-constant err-invalid-string (err u112))
(define-constant err-invalid-rating (err u113))
(define-constant err-invalid-recipient (err u114))

;; Maximum amount limit (adjust based on your needs)
(define-constant max-proposal-amount u1000000000000) ;; 1 trillion micro-units

;; Data Variables
(define-data-var proposal-count uint u0)
(define-data-var member-count uint u0)
(define-data-var quorum-percentage uint u51) ;; 51% quorum required
(define-data-var voting-period uint u1440) ;; ~10 days in blocks (assuming 10 min blocks)

;; Data Maps
(define-map members principal bool)
(define-map member-voting-power principal uint)
(define-map member-reputation principal uint)

(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 50),
    amount: uint,
    recipient: (optional principal),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    executed: bool,
    passed: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint }
)

(define-map logistics-providers
  principal
  {
    name: (string-ascii 100),
    rating: uint,
    completed-shipments: uint,
    active: bool
  }
)

;; Private Functions
(define-private (is-member (address principal))
  (default-to false (map-get? members address))
)

(define-private (get-voting-power (address principal))
  (default-to u1 (map-get? member-voting-power address))
)

(define-private (calculate-quorum (total-votes uint))
  (let
    (
      (total-members (var-get member-count))
      (required-votes (/ (* total-members (var-get quorum-percentage)) u100))
    )
    (>= total-votes required-votes)
  )
)

(define-private (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

(define-private (is-valid-string (str (string-ascii 100)))
  (> (len str) u0)
)

(define-private (is-valid-description (str (string-ascii 500)))
  (> (len str) u0)
)

(define-private (is-valid-proposal-type (str (string-ascii 50)))
  (> (len str) u0)
)

(define-private (is-valid-amount (amount uint))
  (<= amount max-proposal-amount)
)

(define-private (is-valid-recipient (recipient (optional principal)))
  (match recipient
    address (is-member address)
    true ;; None is valid (no recipient needed for some proposal types)
  )
)

;; Public Functions - Membership Management
(define-public (add-member (new-member principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (is-member new-member)) err-already-member)
    (map-set members new-member true)
    (map-set member-voting-power new-member u1)
    (map-set member-reputation new-member u100)
    (var-set member-count (+ (var-get member-count) u1))
    (ok true)
  )
)

(define-public (remove-member (member principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-member member) err-not-member)
    (map-delete members member)
    (var-set member-count (- (var-get member-count) u1))
    (ok true)
  )
)

(define-public (update-voting-power (member principal) (new-power uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-member member) err-not-member)
    (asserts! (> new-power u0) err-invalid-amount)
    (map-set member-voting-power member new-power)
    (ok true)
  )
)

;; Public Functions - Proposal Management
(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (proposal-type (string-ascii 50))
  (amount uint)
  (recipient (optional principal))
)
  (let
    (
      (proposal-id (+ (var-get proposal-count) u1))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height (var-get voting-period)))
    )
    ;; Input validation
    (asserts! (is-member tx-sender) err-not-member)
    (asserts! (is-valid-string title) err-invalid-string)
    (asserts! (is-valid-description description) err-invalid-string)
    (asserts! (is-valid-proposal-type proposal-type) err-invalid-string)
    (asserts! (is-valid-amount amount) err-invalid-amount)
    (asserts! (is-valid-recipient recipient) err-invalid-recipient)
    
    (map-set proposals proposal-id
      {
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        amount: amount,
        recipient: recipient,
        start-block: start-block,
        end-block: end-block,
        yes-votes: u0,
        no-votes: u0,
        executed: false,
        passed: false
      }
    )
    (var-set proposal-count proposal-id)
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-invalid-proposal))
      (voter-power (get-voting-power tx-sender))
      (current-yes (get yes-votes proposal))
      (current-no (get no-votes proposal))
    )
    (asserts! (is-member tx-sender) err-not-member)
    (asserts! (<= stacks-block-height (get end-block proposal)) err-proposal-expired)
    (asserts! (not (has-voted proposal-id tx-sender)) err-already-voted)
    
    (map-set votes 
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-yes, voting-power: voter-power }
    )
    
    (map-set proposals proposal-id
      (merge proposal
        {
          yes-votes: (if vote-yes (+ current-yes voter-power) current-yes),
          no-votes: (if vote-yes current-no (+ current-no voter-power))
        }
      )
    )
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-invalid-proposal))
      (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
      (proposal-passed (and 
        (> (get yes-votes proposal) (get no-votes proposal))
        (calculate-quorum total-votes)
      ))
    )
    (asserts! (>= stacks-block-height (get end-block proposal)) err-proposal-not-ended)
    (asserts! (not (get executed proposal)) err-already-executed)
    
    (map-set proposals proposal-id
      (merge proposal { passed: proposal-passed, executed: true })
    )
    (ok proposal-passed)
  )
)

;; Public Functions - Logistics Provider Management
(define-public (register-provider (name (string-ascii 100)))
  (begin
    (asserts! (is-member tx-sender) err-not-member)
    (asserts! (is-valid-string name) err-invalid-string)
    (map-set logistics-providers tx-sender
      {
        name: name,
        rating: u100,
        completed-shipments: u0,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (update-provider-rating (provider principal) (new-rating uint))
  (let
    (
      (provider-data (unwrap! (map-get? logistics-providers provider) err-invalid-proposal))
    )
    (asserts! (is-member tx-sender) err-not-member)
    (asserts! (is-member provider) err-not-member)
    (asserts! (<= new-rating u100) err-invalid-rating)
    (map-set logistics-providers provider
      (merge provider-data { rating: new-rating })
    )
    (ok true)
  )
)

(define-public (record-shipment-completion (provider principal))
  (let
    (
      (provider-data (unwrap! (map-get? logistics-providers provider) err-invalid-proposal))
      (current-shipments (get completed-shipments provider-data))
    )
    (asserts! (is-member tx-sender) err-not-member)
    (asserts! (is-member provider) err-not-member)
    (map-set logistics-providers provider
      (merge provider-data { completed-shipments: (+ current-shipments u1) })
    )
    (ok true)
  )
)

;; Public Functions - Governance Settings
(define-public (update-quorum (new-quorum uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (> new-quorum u0) (<= new-quorum u100)) err-invalid-amount)
    (var-set quorum-percentage new-quorum)
    (ok true)
  )
)

(define-public (update-voting-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-period u0) err-invalid-duration)
    (var-set voting-period new-period)
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (is-dao-member (address principal))
  (is-member address)
)

(define-read-only (get-member-power (address principal))
  (get-voting-power address)
)

(define-read-only (get-member-reputation (address principal))
  (default-to u0 (map-get? member-reputation address))
)

(define-read-only (get-proposal-count)
  (var-get proposal-count)
)

(define-read-only (get-member-count)
  (var-get member-count)
)

(define-read-only (get-quorum-percentage)
  (var-get quorum-percentage)
)

(define-read-only (get-voting-period)
  (var-get voting-period)
)

(define-read-only (get-provider-info (provider principal))
  (map-get? logistics-providers provider)
)

(define-read-only (get-contract-owner)
  contract-owner
)

(define-read-only (get-max-proposal-amount)
  max-proposal-amount
)