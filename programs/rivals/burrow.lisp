; BURROW, by Mole
; Thirty-five metres is all the world there is.

(define (den) (beyond (least distance pillars) rival 4))

; Wait where nothing can be seen, and leave things on the doorstep.
(cond
  ((not (seen? rival)) (move (den)))
  ((> (distance rival) 14) (move (den)))
  ((> (distance rival) 6) (move (+ (bearing rival) 25)))
  (else (circle left)))

(when (< (or (distance missile) 99) 8) (dodge left))

(when (< (heat) 50)
  (fire left-shoulder)
  (fire right-shoulder))

; Anything that comes into the world gets all of it.
(when (and (seen? rival) (< (distance rival) 16) (< (off-aim) 28)
           (< (heat) 85))
  (fire right-arm))
