; MIRAGE, by Faye
; One of us is real. Take your time.

(cond
  ((< (distance wall) 6) (circle left))
  ((< (distance rival) 16) (retreat))
  ((> (distance rival) 36) (advance))
  (else (circle left)))

; Leave a light on, and step away from it.
(when (< (distance rival) 40) (fire left-shoulder))

(when (and (< (off-aim) 25) (< (heat) 70))
  (fire right-arm)
  (fire right-shoulder))
