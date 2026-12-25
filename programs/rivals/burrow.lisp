; BURROW, by Mole
; Thirty-five metres is all the world there is.

(define (lead)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 70)))

; Outside the world there is only where it was last. Go and look.
(cond
  ((not (seen? rival)) (move (+ (bearing rival) 20)))
  ((> (distance rival) 7) (move (+ (bearing rival) 20)))
  (else (circle left)))

(when (< (or (distance missile) 99) 8) (dodge left))
(when (and (seen? rival) (> (distance rival) 12) (< (heat) 55))
  (boost (+ (bearing rival) 20)))

; Things for the doorstep.
(when (and (seen? rival) (< (heat) 60))
  (fire left-shoulder)
  (fire right-shoulder))

; Anything that comes into the world gets all of it.
(when (and (seen? rival) (< (distance rival) 18) (< (off-aim) 28)
           (< (heat) 85))
  (fire right-arm (lead)))
