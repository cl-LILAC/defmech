;; mech: strider steel hand longbow volley mortar flicker hound fan cell glass solo macro
; It is slow and tall. Stay far and keep moving sideways.
(cond
  ((> (distance rival) 18) (move (+ (bearing rival) 35)))
  ((< (distance rival) 12) (move (+ (bearing rival) 110)))
  (else (circle right)))
(when (< (distance missile) 12) (jump))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 60))
  (fire))
