
;; title: experience-tracker
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-SCORE u400)

;; data vars
;;

(define-data-var next-survey-id uint u0)
(define-data-var next-journey-id uint u0)
(define-data-var next-training-id uint u0)
(define-data-var average-satisfaction uint u0)

;; data maps
;;

(define-map surveys
  { id: uint }
  { patient-name: (string-ascii 256), satisfaction-score: uint, response-date: uint, feedback: (string-ascii 256) }
)

(define-map journey-maps
  { id: uint }
  { touchpoint-name: (string-ascii 256), phase: (string-ascii 128), satisfaction: uint, recommendations: (string-ascii 256) }
)

(define-map staff-training
  { id: uint }
  { topic: (string-ascii 256), completion-status: bool, participants: uint, effectiveness-score: uint }
)

;; public functions
;;

(define-public (submit-satisfaction-survey (patient-name (string-ascii 256)) (score uint) (feedback (string-ascii 256)))
  (if (> score u100)
    (err ERR-INVALID-SCORE)
    (let ((new-id (var-get next-survey-id)))
      (begin
        (map-set surveys { id: new-id }
          { patient-name: patient-name, satisfaction-score: score, response-date: burn-block-height, feedback: feedback }
        )
        (var-set next-survey-id (+ new-id u1))
        (var-set average-satisfaction (/ (+ (var-get average-satisfaction) score) u2))
        (ok new-id)
      )
    )
  )
)

(define-public (map-patient-journey (touchpoint (string-ascii 256)) (phase (string-ascii 128)) (satisfaction uint) (recommendations (string-ascii 256)))
  (let ((new-id (var-get next-journey-id)))
    (begin
      (map-set journey-maps { id: new-id }
        { touchpoint-name: touchpoint, phase: phase, satisfaction: satisfaction, recommendations: recommendations }
      )
      (var-set next-journey-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (log-staff-training (topic (string-ascii 256)) (completed bool) (participants uint) (effectiveness uint))
  (let ((new-id (var-get next-training-id)))
    (begin
      (map-set staff-training { id: new-id }
        { topic: topic, completion-status: completed, participants: participants, effectiveness-score: effectiveness }
      )
      (var-set next-training-id (+ new-id u1))
      (ok new-id)
    )
  )
)

;; read only functions
;;

(define-read-only (get-survey (id uint))
  (map-get? surveys { id: id })
)

(define-read-only (get-journey-map (id uint))
  (map-get? journey-maps { id: id })
)

(define-read-only (get-training (id uint))
  (map-get? staff-training { id: id })
)

(define-read-only (get-average-satisfaction)
  (ok (var-get average-satisfaction))
)

(define-read-only (get-survey-score (survey-id uint))
  (match (map-get? surveys { id: survey-id })
    survey (ok (get satisfaction-score survey))
    (err ERR-NOT-FOUND)
  )
)

;; private functions
;;

