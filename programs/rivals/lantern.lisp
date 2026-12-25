; LANTERN, by Glim
; Follow the light. That is what it is for.

; Leave a light, and be somewhere else.
(cond
  ((< (distance wall) 6) (circle right))
  ((< (distance rival) 24) (move (+ (bearing rival) 140)))
  ((> (distance rival) 40) (move (+ (bearing rival) 30)))
  (else (circle right)))

(cond
  ((< (or (distance missile) 99) 9) (jump))
  ((< (distance rival) 14) (boost (+ (bearing rival) 150))))

(fire right-shoulder)

(when (and (< (off-aim) 25) (< (heat) 70))
  (fire right-arm)
  (fire left-shoulder))
