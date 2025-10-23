;; VerifyNet - Peer-to-Peer Verification Network
;; Participants earn rewards for accurate claim verification

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ALREADY_VERIFIED (err u104))
(define-constant ERR_INVALID_TRUST_SCORE (err u105))
(define-constant ERR_SELF_VERIFICATION (err u106))
(define-constant ERR_EMPTY_STRING (err u107))
(define-constant ERR_INVALID_CLAIM_TYPE (err u108))
(define-constant ERR_INVALID_CLAIM_ID (err u109))
(define-constant ERR_EMPTY_EVIDENCE (err u110))

(define-constant MAX_TRUST_SCORE u100)
(define-constant VERIFICATION_REWARD u7)
(define-constant ACCURACY_BONUS u15)
(define-constant CONSENSUS_THRESHOLD u3)

(define-map validator-profiles
  { validator-id: principal }
  { name: (string-ascii 50), trust-score: uint, verifications-completed: uint, accuracy-rate: uint, total-rewards: uint }
)

(define-map claim-records
  { claim-id: uint }
  { 
    claimer: principal, 
    claim-type: (string-ascii 40), 
    claim-text: (string-ascii 300),
    submitted-at: uint, 
    verified: bool,
    verification-count: uint,
    consensus-reached: bool,
    accuracy-score: uint
  }
)

(define-map verification-entries
  { claim-id: uint, validator: principal }
  { verified: bool }
)

(define-map accuracy-assessments
  { claim-id: uint, assessor: principal }
  { score: uint }
)

(define-data-var next-claim-id uint u1)
(define-data-var network-counter uint u0)

(define-private (is-valid-claim-id (claim-id uint))
  (< claim-id (var-get next-claim-id))
)

(define-public (register-validator (name (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (> (len name) u0) ERR_EMPTY_STRING)
    (asserts! (is-none (map-get? validator-profiles {validator-id: caller})) ERR_ALREADY_EXISTS)
    (ok (map-set validator-profiles 
      {validator-id: caller} 
      {name: name, trust-score: u50, verifications-completed: u0, accuracy-rate: u0, total-rewards: u0}))
  )
)

(define-public (submit-claim (claim-type (string-ascii 40)) (claim-text (string-ascii 300)))
  (let ((caller tx-sender)
        (claim-id (var-get next-claim-id)))
    (asserts! (> (len claim-type) u0) ERR_EMPTY_STRING)
    (asserts! (> (len claim-text) u0) ERR_EMPTY_STRING)
    (var-set network-counter (+ (var-get network-counter) u1))
    
    (map-set claim-records 
      {claim-id: claim-id} 
      { 
        claimer: caller, 
        claim-type: claim-type, 
        claim-text: claim-text,
        submitted-at: (var-get network-counter), 
        verified: false,
        verification-count: u0,
        consensus-reached: false,
        accuracy-score: u0
      })
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (verify-claim (claim-id uint) (evidence-hash (buff 32)))
  (let ((caller tx-sender))
    (asserts! (is-valid-claim-id claim-id) ERR_INVALID_CLAIM_ID)
    (asserts! (> (len evidence-hash) u0) ERR_EMPTY_EVIDENCE)
    (asserts! (is-some (map-get? validator-profiles {validator-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? claim-records {claim-id: claim-id})) ERR_NOT_FOUND)
    
    (let ((claim (unwrap! (map-get? claim-records {claim-id: claim-id}) ERR_NOT_FOUND))
          (validator (unwrap! (map-get? validator-profiles {validator-id: caller}) ERR_NOT_FOUND)))
      
      (asserts! (not (is-eq caller (get claimer claim))) ERR_SELF_VERIFICATION)
      (asserts! (is-none (map-get? verification-entries {claim-id: claim-id, validator: caller})) ERR_ALREADY_VERIFIED)
      
      (map-set verification-entries 
        {claim-id: claim-id, validator: caller} 
        {verified: true})
      
      (let ((new-verification-count (+ (get verification-count claim) u1)))
        
        (map-set claim-records 
          {claim-id: claim-id} 
          (merge claim {
            verification-count: new-verification-count,
            verified: (>= new-verification-count CONSENSUS_THRESHOLD)
          }))
        
        (map-set validator-profiles 
          {validator-id: caller} 
          (merge validator {
            verifications-completed: (+ (get verifications-completed validator) u1),
            total-rewards: (+ (get total-rewards validator) VERIFICATION_REWARD)
          }))
        
        (ok new-verification-count)
      )
    )
  )
)

(define-public (assess-accuracy (claim-id uint) (score uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-claim-id claim-id) ERR_INVALID_CLAIM_ID)
    (asserts! (and (>= score u1) (<= score MAX_TRUST_SCORE)) ERR_INVALID_TRUST_SCORE)
    (asserts! (is-some (map-get? validator-profiles {validator-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? claim-records {claim-id: claim-id})) ERR_NOT_FOUND)
    
    (let ((claim (unwrap! (map-get? claim-records {claim-id: claim-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get claimer claim))) ERR_SELF_VERIFICATION)
      (asserts! (is-none (map-get? accuracy-assessments {claim-id: claim-id, assessor: caller})) ERR_ALREADY_VERIFIED)
      
      (map-set accuracy-assessments 
        {claim-id: claim-id, assessor: caller} 
        {score: score})
      
      (let ((current-total (* (get accuracy-score claim) (get verification-count claim)))
            (new-count (+ (get verification-count claim) u1))
            (new-total (+ current-total score))
            (new-average (/ new-total new-count))
            (assessor (unwrap! (map-get? validator-profiles {validator-id: caller}) ERR_NOT_FOUND)))
        
        (map-set claim-records 
          {claim-id: claim-id} 
          (merge claim {accuracy-score: new-average}))
        
        (map-set validator-profiles 
          {validator-id: caller} 
          (merge assessor {
            accuracy-rate: (+ (get accuracy-rate assessor) u1),
            total-rewards: (+ (get total-rewards assessor) ACCURACY_BONUS)
          }))
        
        (ok new-average)
      )
    )
  )
)

(define-read-only (get-validator-profile (validator-id principal))
  (map-get? validator-profiles {validator-id: validator-id})
)

(define-read-only (get-claim-details (claim-id uint))
  (map-get? claim-records {claim-id: claim-id})
)

(define-read-only (get-total-claims)
  (- (var-get next-claim-id) u1)
)