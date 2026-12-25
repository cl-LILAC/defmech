;; mech: walker steel auto hand none none burst eye fan cell tin solo
; It backs away from whoever walks straight at it. Come in at an angle,
; with your gun on the side it cannot reach.
(cond ((> (distance rival) 12) (move (+ (bearing rival) -35)))
      ((< (distance rival) 6) (move (+ (bearing rival) 150)))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (heat) 90)) (fire))
