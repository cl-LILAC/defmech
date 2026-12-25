; TURBINE, by Sol
; It never stops turning. Neither do I.

(define (ahead-of-them)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 160)))

(cond
  ((< (distance rival) 18) (retreat))
  ((> (distance rival) 34) (advance))
  (else (circle right)))

(when (and (< (off-aim) 25) (< (heat) 70))
  (fire right-arm (ahead-of-them))
  (when (> (energy) 50) (fire left-shoulder)))
