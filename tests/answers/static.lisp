;; mech: walker cage laser buckler none tank burst eye fan dynamo brass solo
; The noise grows with the distance. Close up there is none.
(cond ((> (distance rival) 12) (move (+ (bearing rival) 15)))
      ((< (distance rival) 6) (move (+ (bearing rival) 150)))
      (else (circle right)))
(when (and (< (off-aim) 25) (< (heat) 90)) (fire))
