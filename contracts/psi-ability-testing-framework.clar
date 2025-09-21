;; Psi Ability Testing Framework
;; Standardized protocols for testing telepathy, precognition, and psychokinesis
;; This contract manages test sessions, participant registration, and result validation

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ALREADY_REGISTERED (err u101))
(define-constant ERR_NOT_REGISTERED (err u102))
(define-constant ERR_INVALID_TEST (err u103))
(define-constant ERR_TEST_ACTIVE (err u104))
(define-constant ERR_TEST_INACTIVE (err u105))
(define-constant ERR_INVALID_SCORE (err u106))
(define-constant ERR_INSUFFICIENT_TRIALS (err u107))
(define-constant MIN_TRIALS u25)
(define-constant MAX_TRIALS u1000)
(define-constant SIGNIFICANCE_THRESHOLD u50) ;; 0.05 significance level * 1000

;; Data Variables
(define-data-var next-test-id uint u1)
(define-data-var next-participant-id uint u1)
(define-data-var total-tests-conducted uint u0)
(define-data-var total-participants uint u0)

;; Data Maps

;; Participant registration and qualification tracking
(define-map participants
  { participant-id: uint }
  {
    wallet-address: principal,
    registration-block: uint,
    qualification-score: uint,
    total-tests: uint,
    is-active: bool,
    reputation-score: uint
  }
)

;; Test session management
(define-map test-sessions
  { test-id: uint }
  {
    test-type: (string-ascii 20),
    participant-id: uint,
    researcher-id: principal,
    start-block: uint,
    end-block: (optional uint),
    total-trials: uint,
    correct-trials: uint,
    expected-correct: uint,
    status: (string-ascii 10),
    environmental-hash: (buff 32),
    protocol-version: uint
  }
)

;; Test results and statistical analysis
(define-map test-results
  { test-id: uint }
  {
    hit-rate: uint,
    z-score: int,
    p-value: uint,
    effect-size: int,
    confidence-interval-low: int,
    confidence-interval-high: int,
    is-significant: bool,
    validation-timestamp: uint
  }
)

;; Participant wallet address to ID mapping
(define-map participant-lookup
  { wallet: principal }
  { participant-id: uint }
)

;; Public Functions

;; Register a new participant
(define-public (register-participant (qualification-score uint))
  (let (
    (participant-id (var-get next-participant-id))
    (existing-participant (map-get? participant-lookup { wallet: tx-sender }))
  )
    (asserts! (is-none existing-participant) ERR_ALREADY_REGISTERED)
    (asserts! (and (>= qualification-score u0) (<= qualification-score u100)) ERR_INVALID_SCORE)
    
    ;; Create participant record
    (map-set participants
      { participant-id: participant-id }
      {
        wallet-address: tx-sender,
        registration-block: stacks-block-height,
        qualification-score: qualification-score,
        total-tests: u0,
        is-active: true,
        reputation-score: u50
      }
    )
    
    ;; Create lookup mapping
    (map-set participant-lookup
      { wallet: tx-sender }
      { participant-id: participant-id }
    )
    
    ;; Update counters
    (var-set next-participant-id (+ participant-id u1))
    (var-set total-participants (+ (var-get total-participants) u1))
    
    (ok participant-id)
  )
)

;; Start a new test session
(define-public (start-test-session 
  (test-type (string-ascii 20))
  (participant-id uint)
  (total-trials uint)
  (expected-correct uint)
  (environmental-hash (buff 32))
  (protocol-version uint)
)
  (let (
    (test-id (var-get next-test-id))
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) ERR_NOT_REGISTERED))
  )
    (asserts! (get is-active participant) ERR_NOT_REGISTERED)
    (asserts! (and (>= total-trials MIN_TRIALS) (<= total-trials MAX_TRIALS)) ERR_INSUFFICIENT_TRIALS)
    (asserts! (<= expected-correct total-trials) ERR_INVALID_SCORE)
    
    ;; Create test session
    (map-set test-sessions
      { test-id: test-id }
      {
        test-type: test-type,
        participant-id: participant-id,
        researcher-id: tx-sender,
        start-block: stacks-block-height,
        end-block: none,
        total-trials: total-trials,
        correct-trials: u0,
        expected-correct: expected-correct,
        status: "active",
        environmental-hash: environmental-hash,
        protocol-version: protocol-version
      }
    )
    
    ;; Update counters
    (var-set next-test-id (+ test-id u1))
    (var-set total-tests-conducted (+ (var-get total-tests-conducted) u1))
    
    (ok test-id)
  )
)

;; Complete test session with results
(define-public (complete-test-session
  (test-id uint)
  (correct-trials uint)
)
  (let (
    (test-session (unwrap! (map-get? test-sessions { test-id: test-id }) ERR_INVALID_TEST))
    (participant-id (get participant-id test-session))
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) ERR_NOT_REGISTERED))
  )
    (asserts! (is-eq (get status test-session) "active") ERR_TEST_INACTIVE)
    (asserts! (<= correct-trials (get total-trials test-session)) ERR_INVALID_SCORE)
    (asserts! (or (is-eq tx-sender (get researcher-id test-session)) 
                  (is-eq tx-sender (get wallet-address participant))) ERR_UNAUTHORIZED)
    
    ;; Update test session
    (map-set test-sessions
      { test-id: test-id }
      (merge test-session {
        correct-trials: correct-trials,
        end-block: (some stacks-block-height),
        status: "completed"
      })
    )
    
    ;; Calculate and store results
    (let (
      (hit-rate (calculate-hit-rate correct-trials (get total-trials test-session)))
      (z-score (calculate-z-score correct-trials (get total-trials test-session) (get expected-correct test-session)))
      (p-value (calculate-p-value z-score))
      (effect-size (calculate-effect-size correct-trials (get total-trials test-session) (get expected-correct test-session)))
      (is-significant (< p-value SIGNIFICANCE_THRESHOLD))
    )
      
      (map-set test-results
        { test-id: test-id }
        {
          hit-rate: hit-rate,
          z-score: z-score,
          p-value: p-value,
          effect-size: effect-size,
          confidence-interval-low: (- z-score 1960),
          confidence-interval-high: (+ z-score 1960),
          is-significant: is-significant,
          validation-timestamp: stacks-block-height
        }
      )
      
      ;; Update participant statistics
      (map-set participants
        { participant-id: participant-id }
        (merge participant {
          total-tests: (+ (get total-tests participant) u1),
          reputation-score: (update-reputation-score (get reputation-score participant) is-significant)
        })
      )
      
      (ok { test-id: test-id, hit-rate: hit-rate, z-score: z-score, p-value: p-value, is-significant: is-significant })
    )
  )
)

;; Deactivate participant
(define-public (deactivate-participant (participant-id uint))
  (let (
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) ERR_NOT_REGISTERED))
  )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) 
                  (is-eq tx-sender (get wallet-address participant))) ERR_UNAUTHORIZED)
    
    (map-set participants
      { participant-id: participant-id }
      (merge participant { is-active: false })
    )
    
    (ok true)
  )
)

;; Read Only Functions

;; Get participant information
(define-read-only (get-participant (participant-id uint))
  (map-get? participants { participant-id: participant-id })
)

;; Get participant ID by wallet address
(define-read-only (get-participant-id (wallet principal))
  (map-get? participant-lookup { wallet: wallet })
)

;; Get test session details
(define-read-only (get-test-session (test-id uint))
  (map-get? test-sessions { test-id: test-id })
)

;; Get test results
(define-read-only (get-test-results (test-id uint))
  (map-get? test-results { test-id: test-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-tests: (var-get total-tests-conducted),
    total-participants: (var-get total-participants),
    next-test-id: (var-get next-test-id),
    next-participant-id: (var-get next-participant-id)
  }
)

;; Private Functions

;; Calculate hit rate as percentage * 100
(define-private (calculate-hit-rate (correct-trials uint) (total-trials uint))
  (if (> total-trials u0)
    (/ (* correct-trials u10000) total-trials)
    u0
  )
)

;; Calculate z-score * 1000 for precision
(define-private (calculate-z-score (observed uint) (total-trials uint) (expected uint))
  (let (
    (expected-rate (/ (* expected u1000) total-trials))
    (observed-rate (/ (* observed u1000) total-trials))
    (variance (/ (* expected-rate (- u1000 expected-rate)) total-trials))
  )
    (if (> variance u0)
      (to-int (/ (* (- observed-rate expected-rate) u1000) (simple-sqrt variance)))
      0
    )
  )
)

;; Calculate p-value from z-score (simplified approximation)
(define-private (calculate-p-value (z-score int))
  (let (
    (abs-z (if (< z-score 0) (* z-score -1) z-score))
  )
    (if (> abs-z 2580)
      u100
      (if (> abs-z 1960)
        u500
        u1000
      )
    )
  )
)

;; Calculate effect size (Cohen's d) * 1000
(define-private (calculate-effect-size (observed uint) (total-trials uint) (expected uint))
  (let (
    (expected-rate (/ (* expected u1000) total-trials))
    (observed-rate (/ (* observed u1000) total-trials))
    (pooled-sd (simple-sqrt (/ (* expected-rate (- u1000 expected-rate)) total-trials)))
  )
    (if (> pooled-sd u0)
      (to-int (/ (* (- observed-rate expected-rate) u1000) pooled-sd))
      0
    )
  )
)

;; Update reputation score based on test performance
(define-private (update-reputation-score (current-score uint) (is-significant bool))
  (let (
    (adjustment (if is-significant u5 u0))
  )
    (if (and (< current-score u95) (> adjustment u0))
      (+ current-score adjustment)
      (if (and (> current-score u5) (not is-significant))
        (- current-score u2)
        current-score
      )
    )
  )
)

;; Simple square root approximation
(define-private (simple-sqrt (n uint))
  (if (<= n u4)
    (if (<= n u1) u1 u2)
    (let ((guess (/ n u2)))
      (/ (+ guess (/ n guess)) u2)
    )
  )
)

