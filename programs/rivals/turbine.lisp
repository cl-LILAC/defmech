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

; The small gun is for whatever they send ahead of themselves.
(cond
  ((< (or (distance missile) 99) 30) (fire left-arm missile))
  ((and (< (off-aim) 25) (< (heat) 80)) (fire left-arm)))

; Something is coming. Be somewhere else.
(when (< (or (distance missile) 99) 9) (jump))
