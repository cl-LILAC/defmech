;; mech: walker steel auto scatter mortar none burst eye fan cell brass solo
; It takes the right hand first. Carry a gun in each, and something it cannot see coming.
(cond ((> (distance rival) 14) (move (+ (bearing rival) -35)))
      ((< (distance rival) 6) (move (+ (bearing rival) 150)))
      (else (circle left)))
(when (< (distance rival) 8) (dodge left))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 90)) (fire))
