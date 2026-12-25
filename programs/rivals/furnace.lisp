; FURNACE, by Ruk
; They all watch the heat. I bought a bigger radiator.

(cond
  ((> (distance rival) 5) (advance))
  (else (circle left)))

(when (and (> (distance rival) 20) (< (heat) 45))
  (boost rival))

; Nose to nose, and never stop.
(when (and (< (off-aim) 28) (< (heat) 88))
  (fire right-arm))
