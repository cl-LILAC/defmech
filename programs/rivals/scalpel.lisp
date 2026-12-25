; SCALPEL, by Vesna
; I do not fight mechs. I fight what they are holding.

(define (next-thing)
  (or (part rival right-arm) (part rival left-shoulder)
      (part rival left-arm) (part rival right-shoulder)
      rival))

(cond
  ((< (distance wall) 6) (circle left))
  ((< (distance rival) 20) (retreat))
  (else (circle left)))

(when (and (< (distance rival) 9) (ready? boosters))
  (boost (+ (bearing rival) 150)))

; Missiles are so vague.
(when (< (distance missile) 12) (jump))

(when (and (< (off-aim) 25) (< (heat) 70))
  (fire right-arm (next-thing)))
