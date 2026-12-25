;; mech: walker steel hand auto none none burst eye fan cell tin solo
; It waits behind a pillar. Come in on a curve, so that the pillar
; is not between you.
(cond
  ((> (distance rival) 14) (move (+ (bearing rival) 50)))
  ((< (distance rival) 12) (move (+ (bearing rival) 110)))
  (else (circle right)))
(when (< (distance rival) 8) (dodge left))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 90))
  (fire))
