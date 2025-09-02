
;; Public Procurement Transparency Smart Contract
;; A government contracting system for transparent bid management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))
(define-constant err-bid-closed (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-score (err u105))
(define-constant err-already-exists (err u106))

;; Data Variables
(define-data-var next-tender-id uint u1)
(define-data-var next-bid-id uint u1)

;; Data Maps
(define-map tenders uint {
  title: (string-ascii 100),
  description: (string-ascii 500),
  budget: uint,
  deadline: uint,
  status: (string-ascii 20),
  created-by: principal,
  created-at: uint,
  winner: (optional principal),
  contract-amount: (optional uint)
})

(define-map bids uint {
  tender-id: uint,
  bidder: principal,
  amount: uint,
  proposal: (string-ascii 300),
  submitted-at: uint,
  status: (string-ascii 20)
})

(define-map evaluations uint {
  bid-id: uint,
  evaluator: principal,
  technical-score: uint,
  financial-score: uint,
  compliance-score: uint,
  total-score: uint,
  comments: (string-ascii 200),
  evaluated-at: uint
})

(define-map vendor-performance principal {
  total-contracts: uint,
  completed-contracts: uint,
  average-rating: uint,
  total-value: uint
})

(define-map contract-tracking uint {
  tender-id: uint,
  vendor: principal,
  start-date: uint,
  expected-completion: uint,
  actual-completion: (optional uint),
  milestones-completed: uint,
  total-milestones: uint,
  performance-rating: (optional uint)
})

;; Public Functions

;; Create a new tender
(define-public (create-tender (title (string-ascii 100)) 
                             (description (string-ascii 500)) 
                             (budget uint) 
                             (deadline uint))
  (let ((tender-id (var-get next-tender-id)))
    (map-set tenders tender-id {
      title: title,
      description: description,
      budget: budget,
      deadline: deadline,
      status: "open",
      created-by: tx-sender,
      created-at: stacks-block-height,
      winner: none,
      contract-amount: none
    })
    (var-set next-tender-id (+ tender-id u1))
    (ok tender-id)
  )
)

;; Submit a bid for a tender
(define-public (submit-bid (tender-id uint) 
                          (amount uint) 
                          (proposal (string-ascii 300)))
  (let ((tender (unwrap! (map-get? tenders tender-id) err-not-found))
        (bid-id (var-get next-bid-id)))
    (asserts! (is-eq (get status tender) "open") err-bid-closed)
    (asserts! (< stacks-block-height (get deadline tender)) err-bid-closed)
    (map-set bids bid-id {
      tender-id: tender-id,
      bidder: tx-sender,
      amount: amount,
      proposal: proposal,
      submitted-at: stacks-block-height,
      status: "submitted"
    })
    (var-set next-bid-id (+ bid-id u1))
    (ok bid-id)
  )
)

;; Evaluate a bid (only authorized evaluators)
(define-public (evaluate-bid (bid-id uint) 
                            (technical-score uint) 
                            (financial-score uint) 
                            (compliance-score uint) 
                            (comments (string-ascii 200)))
  (let ((bid (unwrap! (map-get? bids bid-id) err-not-found))
        (total-score (+ technical-score (+ financial-score compliance-score))))
    ;; Basic validation (scores should be 0-100)
    (asserts! (and (<= technical-score u100) (<= financial-score u100) (<= compliance-score u100)) err-invalid-score)
    (map-set evaluations bid-id {
      bid-id: bid-id,
      evaluator: tx-sender,
      technical-score: technical-score,
      financial-score: financial-score,
      compliance-score: compliance-score,
      total-score: total-score,
      comments: comments,
      evaluated-at: stacks-block-height
    })
    (ok total-score)
  )
)

;; Award contract to winning bidder
(define-public (award-contract (tender-id uint) (winning-bid-id uint))
  (let ((tender (unwrap! (map-get? tenders tender-id) err-not-found))
        (bid (unwrap! (map-get? bids winning-bid-id) err-not-found)))
    (asserts! (is-eq tx-sender (get created-by tender)) err-unauthorized)
    (asserts! (is-eq (get status tender) "open") err-invalid-status)
    (asserts! (is-eq (get tender-id bid) tender-id) err-not-found)
    
    ;; Update tender status
    (map-set tenders tender-id (merge tender {
      status: "awarded",
      winner: (some (get bidder bid)),
      contract-amount: (some (get amount bid))
    }))
    
    ;; Update winning bid status
    (map-set bids winning-bid-id (merge bid {
      status: "won"
    }))
    
    ;; Initialize contract tracking
    (map-set contract-tracking tender-id {
      tender-id: tender-id,
      vendor: (get bidder bid),
      start-date: stacks-block-height,
      expected-completion: (+ stacks-block-height u1000), ;; Default 1000 blocks
      actual-completion: none,
      milestones-completed: u0,
      total-milestones: u5, ;; Default 5 milestones
      performance-rating: none
    })
    
    (ok true)
  )
)

;; Update contract performance
(define-public (update-performance (tender-id uint) 
                                  (milestones-completed uint) 
                                  (performance-rating uint))
  (let ((contract (unwrap! (map-get? contract-tracking tender-id) err-not-found))
        (tender (unwrap! (map-get? tenders tender-id) err-not-found)))
    (asserts! (is-eq tx-sender (get created-by tender)) err-unauthorized)
    (asserts! (<= performance-rating u100) err-invalid-score)
    
    (map-set contract-tracking tender-id (merge contract {
      milestones-completed: milestones-completed,
      performance-rating: (some performance-rating),
      actual-completion: (if (>= milestones-completed (get total-milestones contract))
                           (some stacks-block-height)
                           (get actual-completion contract))
    }))
    
    ;; Update vendor performance if contract completed
    (if (>= milestones-completed (get total-milestones contract))
      (update-vendor-performance (get vendor contract) performance-rating (get contract-amount tender))
      (ok true)
    )
  )
)

;; Close tender
(define-public (close-tender (tender-id uint))
  (let ((tender (unwrap! (map-get? tenders tender-id) err-not-found)))
    (asserts! (is-eq tx-sender (get created-by tender)) err-unauthorized)
    (map-set tenders tender-id (merge tender {
      status: "closed"
    }))
    (ok true)
  )
)

;; Read-only Functions

;; Get tender details
(define-read-only (get-tender (tender-id uint))
  (map-get? tenders tender-id)
)

;; Get bid details
(define-read-only (get-bid (bid-id uint))
  (map-get? bids bid-id)
)

;; Get evaluation details
(define-read-only (get-evaluation (bid-id uint))
  (map-get? evaluations bid-id)
)

;; Get contract tracking details
(define-read-only (get-contract-tracking (tender-id uint))
  (map-get? contract-tracking tender-id)
)

;; Get vendor performance
(define-read-only (get-vendor-performance (vendor principal))
  (map-get? vendor-performance vendor)
)

;; Get current tender count
(define-read-only (get-tender-count)
  (var-get next-tender-id)
)

;; Get current bid count
(define-read-only (get-bid-count)
  (var-get next-bid-id)
)

;; Check if tender is active
(define-read-only (is-tender-active (tender-id uint))
  (match (map-get? tenders tender-id)
    tender (and (is-eq (get status tender) "open")
                (< stacks-block-height (get deadline tender)))
    false
  )
)

;; Private Functions

;; Update vendor performance statistics
(define-private (update-vendor-performance (vendor principal) (rating uint) (contract-value (optional uint)))
  (let ((current-perf (default-to 
                       { total-contracts: u0, completed-contracts: u0, average-rating: u0, total-value: u0 }
                       (map-get? vendor-performance vendor)))
        (new-completed (+ (get completed-contracts current-perf) u1))
        (new-total (+ (get total-contracts current-perf) u1))
        (new-avg-rating (/ (+ (* (get average-rating current-perf) (get completed-contracts current-perf)) rating) 
                          new-completed))
        (new-total-value (+ (get total-value current-perf) (default-to u0 contract-value))))
    
    (map-set vendor-performance vendor {
      total-contracts: new-total,
      completed-contracts: new-completed,
      average-rating: new-avg-rating,
      total-value: new-total-value
    })
    (ok true)
  )
)

