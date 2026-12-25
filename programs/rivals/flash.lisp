; FLASH, by Rin
; Why save any for later? There might not be a later.

(cond
  ((< (distance wall) 6) (circle left))
  ((> (distance rival) 26) (advance))
  (else (circle right)))

(when (and (ready? boosters) (> (off-aim) 30)) (dodge right))

; As fast as the light will go.
(when (< (off-aim) 25) (fire right-arm))
