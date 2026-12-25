;; mech: walker steel hand auto none none burst eye fan cell tin solo
; It comes straight in, and its shotgun reaches 19 metres. Meet it
; sideways.
(cond
  ((> (distance rival) 24) (move (+ (bearing rival) 35)))
  ((< (distance rival) 8) (move (+ (bearing rival) 150)))
  (else (circle right)))
(when (> (off-aim) 40) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 70))
  (fire))
