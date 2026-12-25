;; mech: springer slab hand auto none none burst hound fan cell brass solo survey
; Its missiles need room to turn. Stay near, and step aside when
; they come.
(cond
  ((> (distance rival) 12) (move (+ (bearing rival) 50)))
  ((< (distance rival) 12) (move (+ (bearing rival) 150)))
  (else (circle right)))
(when (< (distance rival) 8) (dodge left))
(when (< (distance missile) 10) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 45))
  (fire))
