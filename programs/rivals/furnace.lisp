; FURNACE, by Ruk
; They all watch the heat. I bought a bigger radiator.

(cond
  ((> (distance rival) 12) (advance))
  (else (circle right)))

(when (and (> (distance rival) 16) (< (heat) 40)) (boost rival))

(when (and (< (distance rival) 17) (< (off-aim) 28) (< (heat) 86))
  (fire))
