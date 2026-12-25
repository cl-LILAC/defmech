;; mech: strider steel repeater carbine cluster none burst hound fan cell glass solo survey sorter macro
; The wall is on its left and it turns slowly. Be quicker than it
; turns.
(cond
  ((> (distance rival) 12) (move (+ (bearing rival) 0)))
  ((< (distance rival) 8) (move (+ (bearing rival) -140)))
  (else (circle left)))
(when (< (distance rival) 8) (dodge left))
(when (< (distance missile) 12) (jump))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 45))
  (fire))
