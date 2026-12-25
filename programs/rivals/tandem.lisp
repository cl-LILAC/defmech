; TANDEM, by Dee
; Two hands. It would be a waste to use one.

(cond
  ((< (distance wall) 6) (move (+ (bearing wall) 100)))
  ((> (distance rival) 18) (advance))
  ((< (distance rival) 9) (retreat))
  (else (circle left)))

; The big one when it is cool. The small one never stops.
(when (< (off-aim) 25)
  (when (< (heat) 60) (fire right-arm))
  (when (< (heat) 85) (fire left-arm)))
