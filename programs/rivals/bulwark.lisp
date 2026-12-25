; BULWARK, by Otto
; Knock all you like.

(cond
  ((> (distance rival) 14) (advance))
  (else (circle left)))            ; the shield stays between us

(when (and (< (off-aim) 25) (< (heat) 75))
  (fire right-arm)
  (when (< (heat) 40) (fire left-shoulder)))
