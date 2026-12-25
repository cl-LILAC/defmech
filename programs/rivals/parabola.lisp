; PARABOLA, by Quill
; A wall is only a wall if you think in straight lines.

(define (hiding-place)
  (beyond (least distance pillars) rival 4))

; A bomb is in the air for a second and a half.
(define (landing)
  (spot rival (course rival) (/ (* 3 (speed rival)) 2)))

; Out to take a sighting, back in to reload.
(cond
  ((< (distance rival) 10) (retreat))
  ((ready? left-shoulder) (circle right))
  (else (move (hiding-place))))

(when (and (clear? rival) (< (heat) 70))
  (fire left-shoulder (landing)))

(when (and (clear? rival) (< (off-aim) 25) (< (heat) 30))
  (fire right-arm))
