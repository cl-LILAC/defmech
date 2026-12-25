;; mech: hauler steel carbine buckler tank howitzer comet hound bellows cell glass solo scope survey
; A scope does not care which one is brighter.
(cond
  ((> (distance rival) 24) (move (+ (bearing rival) -35)))
  ((< (distance rival) 12) (move (+ (bearing rival) 180)))
  (else (circle right)))
(when (< (distance missile) 10) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 70))
  (fire))
