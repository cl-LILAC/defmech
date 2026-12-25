; PONDER, by Old Tam
; Let me think about that. No, do not rush me.

(define (ahead-of-them time)
  (spot rival (course rival) (/ (* (speed rival) time) 10)))

(cond
  ((< (distance wall) 6) (circle left))
  ((< (distance rival) 20) (retreat))
  ((> (distance rival) 40) (advance))
  (else (circle left)))

; A bomb takes a second and a half. A rail shell takes what it takes.
(when (ready? left-shoulder) (fire left-shoulder (ahead-of-them 15)))
(when (and (< (off-aim) 25) (< (heat) 70) (> (energy) 30))
  (fire right-arm (ahead-of-them (/ (distance rival) 16))))
