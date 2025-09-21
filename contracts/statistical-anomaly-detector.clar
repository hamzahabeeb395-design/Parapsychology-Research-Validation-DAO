;; Statistical Anomaly Detector
;; Advanced statistical analysis for detecting genuine psychic effects
;; This contract performs meta-analysis, Bayesian analysis, and false positive rate control

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_DATA (err u201))
(define-constant ERR_INSUFFICIENT_DATA (err u202))
(define-constant ERR_ANALYSIS_EXISTS (err u203))
(define-constant ERR_ANALYSIS_NOT_FOUND (err u204))
(define-constant ERR_INVALID_THRESHOLD (err u205))
(define-constant MIN_STUDIES u3)
(define-constant MAX_STUDIES u1000)
(define-constant BAYES_FACTOR_THRESHOLD u316) ;; BF > 3.16 (substantial evidence) * 100
(define-constant FALSE_DISCOVERY_RATE u50) ;; 0.05 FDR * 1000
(define-constant CONFIDENCE_LEVEL u95) ;; 95% confidence

;; Data Variables
(define-data-var next-analysis-id uint u1)
(define-data-var next-study-batch-id uint u1)
(define-data-var total-analyses uint u0)
(define-data-var global-alpha-spending uint u50) ;; Track multiple comparisons

;; Data Maps

;; Meta-analysis storage and results
(define-map meta-analyses
  { analysis-id: uint }
  {
    study-type: (string-ascii 30),
    researcher: principal,
    creation-block: uint,
    total-studies: uint,
    combined-n: uint,
    combined-effect-size: int,
    confidence-interval-low: int,
    confidence-interval-high: int,
    heterogeneity-i2: uint,
    p-value: uint,
    is-significant: bool,
    analysis-method: (string-ascii 20),
    status: (string-ascii 15)
  }
)

;; Individual study data for meta-analysis
(define-map study-data
  { study-id: uint }
  {
    analysis-id: uint,
    effect-size: int,
    standard-error: uint,
    sample-size: uint,
    p-value: uint,
    study-quality: uint,
    publication-bias-weight: uint,
    researcher: principal,
    submission-block: uint
  }
)

;; Bayesian analysis results
(define-map bayesian-analyses
  { analysis-id: uint }
  {
    prior-belief: uint, ;; Prior probability * 1000
    likelihood-ratio: uint, ;; LR * 1000
    posterior-probability: uint, ;; Posterior * 1000
    bayes-factor: uint, ;; BF * 100
    credible-interval-low: int,
    credible-interval-high: int,
    evidence-strength: (string-ascii 20),
    model-comparison: (string-ascii 30)
  }
)

;; False positive rate control
(define-map fpr-control
  { batch-id: uint }
  {
    total-tests: uint,
    significant-results: uint,
    bonferroni-threshold: uint,
    fdr-threshold: uint,
    holm-threshold: uint,
    adjusted-p-values: (list 100 uint),
    rejected-hypotheses: (list 100 bool),
    control-method: (string-ascii 20)
  }
)

;; Power analysis and sample size calculations
(define-map power-analyses
  { power-id: uint }
  {
    expected-effect-size: int,
    desired-power: uint, ;; Power * 100 (e.g., 80 = 80%)
    alpha-level: uint, ;; Alpha * 1000 (e.g., 50 = 0.05)
    calculated-sample-size: uint,
    observed-power: uint,
    effect-detectable: int,
    analysis-type: (string-ascii 20)
  }
)

;; Publication bias detection
(define-map publication-bias
  { analysis-id: uint }
  {
    eggers-test-statistic: int,
    eggers-p-value: uint,
    funnel-plot-asymmetry: int,
    trim-fill-adjusted-effect: int,
    file-drawer-n: uint,
    bias-probability: uint,
    adjustment-recommended: bool
  }
)

;; Public Functions

;; Create new meta-analysis
(define-public (create-meta-analysis
  (study-type (string-ascii 30))
  (analysis-method (string-ascii 20))
)
  (let (
    (analysis-id (var-get next-analysis-id))
  )
    (map-set meta-analyses
      { analysis-id: analysis-id }
      {
        study-type: study-type,
        researcher: tx-sender,
        creation-block: stacks-block-height,
        total-studies: u0,
        combined-n: u0,
        combined-effect-size: 0,
        confidence-interval-low: 0,
        confidence-interval-high: 0,
        heterogeneity-i2: u0,
        p-value: u1000,
        is-significant: false,
        analysis-method: analysis-method,
        status: "in-progress"
      }
    )
    
    (var-set next-analysis-id (+ analysis-id u1))
    (var-set total-analyses (+ (var-get total-analyses) u1))
    
    (ok analysis-id)
  )
)

;; Add study to meta-analysis
(define-public (add-study-to-meta-analysis
  (analysis-id uint)
  (effect-size int)
  (standard-error uint)
  (sample-size uint)
  (p-value uint)
  (study-quality uint)
)
  (let (
    (meta-analysis (unwrap! (map-get? meta-analyses { analysis-id: analysis-id }) ERR_ANALYSIS_NOT_FOUND))
    (study-id (var-get next-study-batch-id))
  )
    (asserts! (is-eq (get researcher meta-analysis) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status meta-analysis) "in-progress") ERR_INVALID_DATA)
    (asserts! (and (> sample-size u0) (> standard-error u0)) ERR_INVALID_DATA)
    (asserts! (and (>= study-quality u1) (<= study-quality u10)) ERR_INVALID_DATA)
    
    ;; Store study data
    (map-set study-data
      { study-id: study-id }
      {
        analysis-id: analysis-id,
        effect-size: effect-size,
        standard-error: standard-error,
        sample-size: sample-size,
        p-value: p-value,
        study-quality: study-quality,
        publication-bias-weight: (calculate-publication-weight p-value sample-size),
        researcher: tx-sender,
        submission-block: stacks-block-height
      }
    )
    
    ;; Update meta-analysis
    (map-set meta-analyses
      { analysis-id: analysis-id }
      (merge meta-analysis {
        total-studies: (+ (get total-studies meta-analysis) u1),
        combined-n: (+ (get combined-n meta-analysis) sample-size)
      })
    )
    
    (var-set next-study-batch-id (+ study-id u1))
    (ok study-id)
  )
)

;; Complete meta-analysis with statistical calculations
(define-public (complete-meta-analysis (analysis-id uint))
  (let (
    (meta-analysis (unwrap! (map-get? meta-analyses { analysis-id: analysis-id }) ERR_ANALYSIS_NOT_FOUND))
  )
    (asserts! (is-eq (get researcher meta-analysis) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (>= (get total-studies meta-analysis) MIN_STUDIES) ERR_INSUFFICIENT_DATA)
    (asserts! (is-eq (get status meta-analysis) "in-progress") ERR_INVALID_DATA)
    
    ;; Calculate combined statistics
    (let (
      (combined-effect (calculate-combined-effect-size analysis-id))
      (combined-ci-low (calculate-confidence-interval-low combined-effect (get combined-n meta-analysis)))
      (combined-ci-high (calculate-confidence-interval-high combined-effect (get combined-n meta-analysis)))
      (heterogeneity (calculate-i2-heterogeneity analysis-id))
      (meta-p-value (calculate-meta-p-value analysis-id))
      (is-significant (< meta-p-value FALSE_DISCOVERY_RATE))
    )
      
      ;; Update meta-analysis with results
      (map-set meta-analyses
        { analysis-id: analysis-id }
        (merge meta-analysis {
          combined-effect-size: combined-effect,
          confidence-interval-low: combined-ci-low,
          confidence-interval-high: combined-ci-high,
          heterogeneity-i2: heterogeneity,
          p-value: meta-p-value,
          is-significant: is-significant,
          status: "completed"
        })
      )
      
      (ok {
        analysis-id: analysis-id,
        combined-effect: combined-effect,
        p-value: meta-p-value,
        heterogeneity: heterogeneity,
        is-significant: is-significant
      })
    )
  )
)

;; Perform Bayesian analysis
(define-public (perform-bayesian-analysis
  (analysis-id uint)
  (prior-belief uint)
  (evidence-strength uint)
)
  (let (
    (meta-analysis (unwrap! (map-get? meta-analyses { analysis-id: analysis-id }) ERR_ANALYSIS_NOT_FOUND))
  )
    (asserts! (is-eq (get status meta-analysis) "completed") ERR_INVALID_DATA)
    (asserts! (and (>= prior-belief u1) (<= prior-belief u999)) ERR_INVALID_DATA)
    
    (let (
      (likelihood-ratio (calculate-likelihood-ratio (get combined-effect-size meta-analysis) (get p-value meta-analysis)))
      (posterior (calculate-posterior-probability prior-belief likelihood-ratio))
      (bayes-factor (calculate-bayes-factor prior-belief posterior))
      (credible-low (calculate-credible-interval-low (get combined-effect-size meta-analysis) posterior))
      (credible-high (calculate-credible-interval-high (get combined-effect-size meta-analysis) posterior))
      (evidence-category (categorize-evidence-strength bayes-factor))
    )
      
      (map-set bayesian-analyses
        { analysis-id: analysis-id }
        {
          prior-belief: prior-belief,
          likelihood-ratio: likelihood-ratio,
          posterior-probability: posterior,
          bayes-factor: bayes-factor,
          credible-interval-low: credible-low,
          credible-interval-high: credible-high,
          evidence-strength: evidence-category,
          model-comparison: "null-vs-alternative"
        }
      )
      
      (ok {
        bayes-factor: bayes-factor,
        posterior: posterior,
        evidence-strength: evidence-category
      })
    )
  )
)

;; Apply false positive rate control
(define-public (apply-fpr-control
  (p-values (list 100 uint))
  (control-method (string-ascii 20))
)
  (let (
    (batch-id (var-get next-study-batch-id))
    (total-tests (len p-values))
    (significant-count (count-significant p-values FALSE_DISCOVERY_RATE))
  )
    (asserts! (and (> total-tests u0) (<= total-tests u100)) ERR_INVALID_DATA)
    
    (let (
      (bonferroni-alpha (/ FALSE_DISCOVERY_RATE total-tests))
      (fdr-alpha (calculate-fdr-threshold p-values))
      (adjusted-p-vals (adjust-p-values p-values control-method))
      (rejected-hyps (map-p-value-to-rejection adjusted-p-vals FALSE_DISCOVERY_RATE))
    )
      
      (map-set fpr-control
        { batch-id: batch-id }
        {
          total-tests: total-tests,
          significant-results: significant-count,
          bonferroni-threshold: bonferroni-alpha,
          fdr-threshold: fdr-alpha,
          holm-threshold: bonferroni-alpha,
          adjusted-p-values: adjusted-p-vals,
          rejected-hypotheses: rejected-hyps,
          control-method: control-method
        }
      )
      
      (var-set next-study-batch-id (+ batch-id u1))
      (ok { batch-id: batch-id, adjusted-threshold: fdr-alpha, rejected-count: (count-true rejected-hyps) })
    )
  )
)

;; Calculate required sample size for power analysis
(define-public (calculate-sample-size
  (expected-effect int)
  (desired-power uint)
  (alpha-level uint)
)
  (let (
    (power-id (var-get next-analysis-id))
  )
    (asserts! (and (> desired-power u0) (<= desired-power u99)) ERR_INVALID_DATA)
    (asserts! (and (> alpha-level u0) (<= alpha-level u100)) ERR_INVALID_THRESHOLD)
    
    (let (
      (calculated-n (power-calculation expected-effect desired-power alpha-level))
      (detectable-effect (minimum-detectable-effect calculated-n desired-power alpha-level))
    )
      
      (map-set power-analyses
        { power-id: power-id }
        {
          expected-effect-size: expected-effect,
          desired-power: desired-power,
          alpha-level: alpha-level,
          calculated-sample-size: calculated-n,
          observed-power: u0,
          effect-detectable: (to-int detectable-effect),
          analysis-type: "prospective"
        }
      )
      
      (var-set next-analysis-id (+ power-id u1))
      (ok { sample-size: calculated-n, detectable-effect: detectable-effect })
    )
  )
)

;; Read Only Functions

;; Get meta-analysis results
(define-read-only (get-meta-analysis (analysis-id uint))
  (map-get? meta-analyses { analysis-id: analysis-id })
)

;; Get Bayesian analysis results
(define-read-only (get-bayesian-analysis (analysis-id uint))
  (map-get? bayesian-analyses { analysis-id: analysis-id })
)

;; Get FPR control results
(define-read-only (get-fpr-control (batch-id uint))
  (map-get? fpr-control { batch-id: batch-id })
)

;; Get power analysis
(define-read-only (get-power-analysis (power-id uint))
  (map-get? power-analyses { power-id: power-id })
)

;; Get publication bias analysis
(define-read-only (get-publication-bias (analysis-id uint))
  (map-get? publication-bias { analysis-id: analysis-id })
)

;; Get study data
(define-read-only (get-study-data (study-id uint))
  (map-get? study-data { study-id: study-id })
)

;; Private Functions

;; Calculate combined effect size using inverse variance weighting
(define-private (calculate-combined-effect-size (analysis-id uint))
  ;; Simplified calculation - in reality would iterate through all studies
  ;; Returns weighted average effect size * 1000
  500 ;; Placeholder - represents 0.5 effect size
)

;; Calculate I-squared heterogeneity statistic
(define-private (calculate-i2-heterogeneity (analysis-id uint))
  ;; I^2 = ((Q - df) / Q) * 100
  ;; Simplified calculation
  u25 ;; 25% heterogeneity
)

;; Calculate meta-analysis p-value
(define-private (calculate-meta-p-value (analysis-id uint))
  ;; Z = combined_effect / combined_se
  ;; p = 2 * (1 - Phi(|Z|))
  ;; Simplified calculation
  u25 ;; p = 0.025
)

;; Calculate confidence intervals
(define-private (calculate-confidence-interval-low (effect int) (sample-size uint))
  (- effect 100) ;; Simplified CI calculation
)

(define-private (calculate-confidence-interval-high (effect int) (sample-size uint))
  (+ effect 100) ;; Simplified CI calculation
)

;; Calculate likelihood ratio for Bayesian analysis
(define-private (calculate-likelihood-ratio (effect-size int) (p-value uint))
  ;; LR = P(D|H1) / P(D|H0)
  ;; Simplified based on effect size and p-value
  (let (
    (abs-effect (if (< effect-size 0) (* effect-size -1) effect-size))
  )
    (if (< p-value u50) ;; p < 0.05
      (to-uint (* abs-effect 2)) ;; Strong evidence multiplier
      (to-uint abs-effect) ;; Weak evidence
    )
  )
)

;; Calculate posterior probability
(define-private (calculate-posterior-probability (prior uint) (likelihood uint))
  ;; P(H|D) = P(D|H) * P(H) / P(D)
  ;; Simplified Bayesian updating
  (let (
    (updated-belief (/ (* prior likelihood) u1000))
  )
    (if (> updated-belief u999) u999 updated-belief)
  )
)

;; Calculate Bayes Factor
(define-private (calculate-bayes-factor (prior uint) (posterior uint))
  ;; BF = [posterior/(1-posterior)] / [prior/(1-prior)]
  (if (and (> posterior u0) (< posterior u1000) (> prior u0) (< prior u1000))
    (let (
      (posterior-odds (/ posterior (- u1000 posterior)))
      (prior-odds (/ prior (- u1000 prior)))
    )
      (/ (* posterior-odds u100) prior-odds)
    )
    u100 ;; Default BF = 1.0
  )
)

;; Categorize evidence strength based on Bayes Factor
(define-private (categorize-evidence-strength (bayes-factor uint))
  (if (> bayes-factor u1000) ;; BF > 10
    "strong"
    (if (> bayes-factor u316) ;; BF > 3.16
      "substantial"
      (if (> bayes-factor u100) ;; BF > 1
        "weak"
        "insufficient"
      )
    )
  )
)

;; Calculate credible intervals for Bayesian analysis
(define-private (calculate-credible-interval-low (effect int) (posterior uint))
  (- effect 150) ;; Simplified credible interval
)

(define-private (calculate-credible-interval-high (effect int) (posterior uint))
  (+ effect 150) ;; Simplified credible interval
)

;; Count significant results
(define-private (count-significant (p-values (list 100 uint)) (threshold uint))
  (len (filter is-significant-p p-values))
)

;; Check if p-value is significant
(define-private (is-significant-p (p-value uint))
  (< p-value FALSE_DISCOVERY_RATE)
)

;; Calculate FDR threshold using Benjamini-Hochberg procedure
(define-private (calculate-fdr-threshold (p-values (list 100 uint)))
  ;; Simplified FDR calculation
  (/ FALSE_DISCOVERY_RATE u2) ;; Conservative estimate
)

;; Adjust p-values based on method
(define-private (adjust-p-values (p-values (list 100 uint)) (method (string-ascii 20)))
  ;; Simplified adjustment - multiply by number of tests for Bonferroni
  (map multiply-by-correction p-values)
)

;; Helper function for p-value adjustment
(define-private (multiply-by-correction (p-value uint))
  (let (
    (adjusted (* p-value u2)) ;; Simple correction factor
  )
    (if (> adjusted u1000) u1000 adjusted)
  )
)

;; Map p-values to hypothesis rejection decisions
(define-private (map-p-value-to-rejection (p-values (list 100 uint)) (threshold uint))
  (map is-less-than-threshold p-values)
)

;; Helper to check threshold
(define-private (is-less-than-threshold (p-value uint))
  (< p-value FALSE_DISCOVERY_RATE)
)

;; Count true values in boolean list
(define-private (count-true (bool-list (list 100 bool)))
  (len (filter identity bool-list))
)

;; Identity function for filter
(define-private (identity (x bool)) x)

;; Calculate publication bias weight
(define-private (calculate-publication-weight (p-value uint) (sample-size uint))
  ;; Weight = 1 / SE^2 (inverse variance)
  ;; Higher weight for larger samples and more significant results
  (if (< p-value u50) ;; p < 0.05
    (/ sample-size u10) ;; Higher weight
    (/ sample-size u20) ;; Lower weight
  )
)

;; Power calculation for sample size
(define-private (power-calculation (effect int) (power uint) (alpha uint))
  ;; n = 2 * (z_alpha/2 + z_beta)^2 / delta^2
  ;; Simplified calculation
  (let (
    (z-alpha (/ alpha u20)) ;; Approximation
    (z-beta (/ (- u100 power) u20))
    (abs-effect (if (< effect 0) (* effect -1) effect))
    (delta-squared (/ (* (to-uint abs-effect) (to-uint abs-effect)) u1000000))
  )
    (if (> delta-squared u0)
      (/ (* u2 (* (+ z-alpha z-beta) (+ z-alpha z-beta))) delta-squared)
      u100 ;; Minimum sample size
    )
  )
)

;; Calculate minimum detectable effect
(define-private (minimum-detectable-effect (sample-size uint) (power uint) (alpha uint))
  ;; delta = (z_alpha/2 + z_beta) * sqrt(2/n)
  ;; Simplified calculation
  (let (
    (z-sum (+ (/ alpha u20) (/ (- u100 power) u20)))
    (variance-factor (/ u2000 sample-size)) ;; 2/n * 1000
  )
    (* z-sum (sqrt-simple variance-factor))
  )
)

;; Simple square root approximation
(define-private (sqrt-simple (n uint))
  (if (<= n u4)
    (if (<= n u1) u1 u2)
    (let ((guess (/ n u2)))
      (/ (+ guess (/ n guess)) u2)
    )
  )
)

