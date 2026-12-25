; STATIC, by Hiss
; Kssshhh. Sorry, were you trying to aim?

(cond
  ((< (distance wall) 6) (circle right))
  ((< (distance rival) 30) (retreat))
  (else (circle right)))

(when (and (seen? rival) (< (off-aim) 20) (< (heat) 70))
  (fire right-arm)
  (fire right-shoulder))
