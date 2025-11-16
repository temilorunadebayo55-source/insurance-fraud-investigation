
(define-map investigations
  { investigation-id: uint }
  {
    reported-by: principal,
    claim-id: uint,
    status: (string-ascii 30),
    risk-score: uint,
    fraud-flags: uint,
    evidence-hash: (buff 32),
    analyst-assigned: (optional principal),
    created-at: uint,
    closed-at: (optional uint)
  }
)

(define-map evidence-records
  { investigation-id: uint, evidence-type: (string-ascii 20) }
  {
    data-hash: (buff 32),
    source: (string-ascii 50),
    timestamp: uint,
    verified: bool
  }
)

(define-map risk-assessments
  { investigation-id: uint }
  {
    data-analysis-score: uint,
    social-media-score: uint,
    surveillance-score: uint,
    overall-risk: uint,
    assessment-date: uint
  }
)

(define-data-var next-investigation-id uint u0)
(define-data-var fraud-threshold uint u75)
(define-data-var high-risk-threshold uint u80)

(define-public (report-potential-fraud (claim-id uint) (evidence-hash (buff 32)))
  (let
    (
      (investigation-id (var-get next-investigation-id))
      (caller tx-sender)
    )
    (begin
      (map-set investigations
        { investigation-id: investigation-id }
        {
          reported-by: caller,
          claim-id: claim-id,
          status: "open",
          risk-score: u0,
          fraud-flags: u0,
          evidence-hash: evidence-hash,
          analyst-assigned: none,
          created-at: burn-block-height,
          closed-at: none
        }
      )
      (var-set next-investigation-id (+ investigation-id u1))
      (ok investigation-id)
    )
  )
)

(define-public (log-evidence
  (investigation-id uint)
  (evidence-type (string-ascii 20))
  (data-hash (buff 32))
  (source (string-ascii 50))
)
  (match (map-get? investigations { investigation-id: investigation-id })
    investigation-data
      (if (is-eq (get status investigation-data) "open")
        (begin
          (map-set evidence-records
            { investigation-id: investigation-id, evidence-type: evidence-type }
            {
              data-hash: data-hash,
              source: source,
              timestamp: burn-block-height,
              verified: false
            }
          )
          (ok true)
        )
        (err u1)
      )
    (err u2)
  )
)

(define-public (analyze-data (investigation-id uint) (analysis-score uint))
  (if (<= analysis-score u100)
    (match (map-get? investigations { investigation-id: investigation-id })
      investigation-data
        (let
          (
            (current-assessment (map-get? risk-assessments { investigation-id: investigation-id }))
            (social-score (if (is-some current-assessment) (get social-media-score (unwrap-panic current-assessment)) u0))
            (surveillance-score (if (is-some current-assessment) (get surveillance-score (unwrap-panic current-assessment)) u0))
            (new-overall (/ (+ analysis-score social-score surveillance-score) u3))
          )
          (begin
            (map-set risk-assessments
              { investigation-id: investigation-id }
              {
                data-analysis-score: analysis-score,
                social-media-score: social-score,
                surveillance-score: surveillance-score,
                overall-risk: new-overall,
                assessment-date: burn-block-height
              }
            )
            (map-set investigations
              { investigation-id: investigation-id }
              (merge investigation-data {
                risk-score: new-overall
              })
            )
            (ok new-overall)
          )
        )
      (err u2)
    )
    (err u3)
  )
)

(define-public (verify-evidence (investigation-id uint) (evidence-type (string-ascii 20)))
  (match (map-get? evidence-records { investigation-id: investigation-id, evidence-type: evidence-type })
    evidence-data
      (begin
        (map-set evidence-records
          { investigation-id: investigation-id, evidence-type: evidence-type }
          (merge evidence-data {
            verified: true
          })
        )
        (ok true)
      )
    (err u4)
  )
)

(define-public (assign-analyst (investigation-id uint) (analyst principal))
  (match (map-get? investigations { investigation-id: investigation-id })
    investigation-data
      (begin
        (map-set investigations
          { investigation-id: investigation-id }
          (merge investigation-data {
            analyst-assigned: (some analyst)
          })
        )
        (ok true)
      )
    (err u2)
  )
)

(define-public (close-investigation (investigation-id uint) (conclusion (string-ascii 50)))
  (match (map-get? investigations { investigation-id: investigation-id })
    investigation-data
      (let
        (
          (risk-data (map-get? risk-assessments { investigation-id: investigation-id }))
          (final-risk (if (is-some risk-data) (get overall-risk (unwrap-panic risk-data)) u0))
          (fraud-determination (if (>= final-risk (var-get fraud-threshold)) "fraud" "clear"))
        )
        (begin
          (map-set investigations
            { investigation-id: investigation-id }
            (merge investigation-data {
              status: fraud-determination,
              closed-at: (some burn-block-height)
            })
          )
          (ok fraud-determination)
        )
      )
    (err u2)
  )
)

(define-read-only (get-investigation (investigation-id uint))
  (map-get? investigations { investigation-id: investigation-id })
)

(define-read-only (get-risk-assessment (investigation-id uint))
  (map-get? risk-assessments { investigation-id: investigation-id })
)

(define-read-only (get-evidence (investigation-id uint) (evidence-type (string-ascii 20)))
  (map-get? evidence-records { investigation-id: investigation-id, evidence-type: evidence-type })
)

(define-read-only (get-next-investigation-id)
  (var-get next-investigation-id)
)

