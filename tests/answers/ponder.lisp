;; mech: skater cage carbine buckler missile tank burst eye fan cell tin solo
; It aims where you were going a sixth of a second ago. Never go the same way for long.
(cond ((> (distance rival) 12) (advance))
      ((< (distance rival) 20) (retreat))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 45)) (fire))
