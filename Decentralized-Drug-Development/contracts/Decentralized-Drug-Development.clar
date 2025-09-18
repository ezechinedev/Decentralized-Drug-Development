;; Decentralized Drug Development Platform
;; Community-driven pharmaceutical research funding and governance

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-PROPOSAL-CLOSED (err u104))
(define-constant ERR-ALREADY-VOTED (err u105))
(define-constant ERR-INSUFFICIENT-FUNDS (err u106))
(define-constant ERR-MILESTONE-NOT-READY (err u107))

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%
(define-data-var min-proposal-amount uint u1000000) ;; 1 STX minimum

;; Data Maps
(define-map research-proposals
  uint
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    researcher: principal,
    target-amount: uint,
    current-funding: uint,
    deadline: uint,
    status: (string-ascii 20), ;; "active", "funded", "completed", "failed"
    milestones-completed: uint,
    total-milestones: uint,
    vote-count: uint,
    approval-votes: uint
  }
)

(define-map proposal-funders
  {proposal-id: uint, funder: principal}
  {amount: uint, vote-weight: uint}
)

(define-map proposal-votes
  {proposal-id: uint, voter: principal}
  {vote: bool, weight: uint}
)

(define-map researcher-profiles
  principal
  {
    reputation-score: uint,
    completed-projects: uint,
    total-funding-received: uint,
    verified: bool
  }
)

(define-map milestones
  {proposal-id: uint, milestone-id: uint}
  {
    description: (string-ascii 200),
    funding-release: uint,
    completed: bool,
    completion-date: (optional uint),
    evidence-hash: (optional (buff 32))
  }
)

;; Funding Functions
(define-public (create-research-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (target-amount uint)
  (duration-blocks uint)
  (total-milestones uint))
  (let
    ((proposal-id (var-get next-proposal-id)))
    (asserts! (>= target-amount (var-get min-proposal-amount)) ERR-INVALID-AMOUNT)
    (asserts! (> total-milestones u0) ERR-INVALID-AMOUNT)
    
    ;; Create proposal
    (map-set research-proposals proposal-id
      {
        title: title,
        description: description,
        researcher: tx-sender,
        target-amount: target-amount,
        current-funding: u0,
        deadline: (+ block-height duration-blocks),
        status: "active",
        milestones-completed: u0,
        total-milestones: total-milestones,
        vote-count: u0,
        approval-votes: u0
      })
    
    ;; Initialize researcher profile if not exists
    (if (is-none (map-get? researcher-profiles tx-sender))
      (map-set researcher-profiles tx-sender
        {
          reputation-score: u50,
          completed-projects: u0,
          total-funding-received: u0,
          verified: false
        })
      true)
    
    ;; Increment next proposal ID
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)))

(define-public (fund-proposal (proposal-id uint) (amount uint))
  (let
    ((proposal (unwrap! (map-get? research-proposals proposal-id) ERR-NOT-FOUND))
     (current-funding (get current-funding proposal))
     (target-amount (get target-amount proposal))
     (deadline (get deadline proposal)))
    
    (asserts! (is-eq (get status proposal) "active") ERR-PROPOSAL-CLOSED)
    (asserts! (<= block-height deadline) ERR-PROPOSAL-CLOSED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update funding
    (let ((new-funding (+ current-funding amount)))
      (map-set research-proposals proposal-id
        (merge proposal {
          current-funding: new-funding,
          status: (if (>= new-funding target-amount) "funded" "active")
        }))
      
      ;; Record funder
      (map-set proposal-funders
        {proposal-id: proposal-id, funder: tx-sender}
        {amount: (+ amount (get amount 
          (default-to {amount: u0, vote-weight: u0}
            (map-get? proposal-funders {proposal-id: proposal-id, funder: tx-sender})))),
         vote-weight: (calculate-vote-weight amount)})
      
      (ok new-funding))))

;; Governance Functions
(define-public (vote-on-milestone 
  (proposal-id uint) 
  (milestone-id uint) 
  (approve bool))
  (let
    ((proposal (unwrap! (map-get? research-proposals proposal-id) ERR-NOT-FOUND))
     (funder-data (unwrap! (map-get? proposal-funders 
       {proposal-id: proposal-id, funder: tx-sender}) ERR-UNAUTHORIZED))
     (vote-key {proposal-id: proposal-id, voter: tx-sender}))
    
    (asserts! (is-none (map-get? proposal-votes vote-key)) ERR-ALREADY-VOTED)
    (asserts! (is-eq (get status proposal) "funded") ERR-PROPOSAL-CLOSED)
    
    ;; Record vote
    (map-set proposal-votes vote-key
      {vote: approve, weight: (get vote-weight funder-data)})
    
    ;; Update proposal vote counts
    (map-set research-proposals proposal-id
      (merge proposal {
        vote-count: (+ (get vote-count proposal) u1),
        approval-votes: (+ (get approval-votes proposal) 
          (if approve (get vote-weight funder-data) u0))
      }))
    
    (ok approve)))

(define-public (submit-milestone-completion 
  (proposal-id uint) 
  (milestone-id uint) 
  (evidence-hash (buff 32)))
  (let
    ((proposal (unwrap! (map-get? research-proposals proposal-id) ERR-NOT-FOUND))
     (milestone-key {proposal-id: proposal-id, milestone-id: milestone-id}))
    
    (asserts! (is-eq tx-sender (get researcher proposal)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status proposal) "funded") ERR-PROPOSAL-CLOSED)
    
    ;; Update milestone
    (map-set milestones milestone-key
      (merge (default-to 
        {description: "", funding-release: u0, completed: false, 
         completion-date: none, evidence-hash: none}
        (map-get? milestones milestone-key))
        {completed: true, 
         completion-date: (some block-height), 
         evidence-hash: (some evidence-hash)}))
    
    (ok true)))

(define-public (approve-milestone-payment 
  (proposal-id uint) 
  (milestone-id uint))
  (let
    ((proposal (unwrap! (map-get? research-proposals proposal-id) ERR-NOT-FOUND))
     (milestone-key {proposal-id: proposal-id, milestone-id: milestone-id})
     (milestone (unwrap! (map-get? milestones milestone-key) ERR-NOT-FOUND)))
    
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (get completed milestone) ERR-MILESTONE-NOT-READY)
    (asserts! (>= (get approval-votes proposal) 
      (/ (* (get current-funding proposal) u60) u100)) ERR-MILESTONE-NOT-READY) ;; 60% approval
    
    ;; Release milestone payment
    (let 
      ((payment-amount (get funding-release milestone))
       (platform-fee (/ (* payment-amount (var-get platform-fee-percentage)) u10000)))
      
      (try! (as-contract (stx-transfer? 
        (- payment-amount platform-fee) 
        tx-sender 
        (get researcher proposal))))
      
      ;; Update milestone completed count
      (map-set research-proposals proposal-id
        (merge proposal {
          milestones-completed: (+ (get milestones-completed proposal) u1),
          status: (if (is-eq (+ (get milestones-completed proposal) u1) 
                             (get total-milestones proposal)) 
                     "completed" 
                     "funded")
        }))
      
      ;; Update researcher reputation
      (let ((researcher-profile (default-to 
            {reputation-score: u50, completed-projects: u0, 
             total-funding-received: u0, verified: false}
            (map-get? researcher-profiles (get researcher proposal)))))
        (map-set researcher-profiles (get researcher proposal)
          (merge researcher-profile {
            reputation-score: (+ (get reputation-score researcher-profile) u5),
            total-funding-received: (+ (get total-funding-received researcher-profile) 
                                     payment-amount)
          })))
      
      (ok payment-amount))))

;; Utility Functions
(define-private (calculate-vote-weight (amount uint))
  (if (<= amount u100000) ;; < 0.1 STX
    u1
    (if (<= amount u1000000) ;; < 1 STX
      u5
      (if (<= amount u10000000) ;; < 10 STX
        u10
        u20))))

;; Read-only Functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? research-proposals proposal-id))

(define-read-only (get-researcher-profile (researcher principal))
  (map-get? researcher-profiles researcher))

(define-read-only (get-milestone 
  (proposal-id uint) 
  (milestone-id uint))
  (map-get? milestones {proposal-id: proposal-id, milestone-id: milestone-id}))

(define-read-only (get-funding-info 
  (proposal-id uint) 
  (funder principal))
  (map-get? proposal-funders {proposal-id: proposal-id, funder: funder}))

(define-read-only (get-platform-stats)
  {
    total-proposals: (- (var-get next-proposal-id) u1),
    platform-fee: (var-get platform-fee-percentage),
    min-proposal-amount: (var-get min-proposal-amount)
  })

;; Admin Functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= new-fee u1000) ERR-INVALID-AMOUNT) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok new-fee)))

(define-public (verify-researcher (researcher principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (let ((profile (default-to 
          {reputation-score: u50, completed-projects: u0, 
           total-funding-received: u0, verified: false}
          (map-get? researcher-profiles researcher))))
      (map-set researcher-profiles researcher
        (merge profile {verified: true}))
      (ok true))))

(define-public (create-milestone 
  (proposal-id uint) 
  (milestone-id uint) 
  (description (string-ascii 200)) 
  (funding-release uint))
  (let
    ((proposal (unwrap! (map-get? research-proposals proposal-id) ERR-NOT-FOUND)))
    
    (asserts! (is-eq tx-sender (get researcher proposal)) ERR-UNAUTHORIZED)
    (asserts! (<= milestone-id (get total-milestones proposal)) ERR-INVALID-AMOUNT)
    
    (map-set milestones 
      {proposal-id: proposal-id, milestone-id: milestone-id}
      {
        description: description,
        funding-release: funding-release,
        completed: false,
        completion-date: none,
        evidence-hash: none
      })
    
    (ok true)))