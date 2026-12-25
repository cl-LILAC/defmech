; BULWARK, by Otto
; Knock all you like.

(define (lead)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 80)))

; Come in on a curve, wall first. Then keep it between us.
(cond
  ((> (distance rival) 14) (move (+ (bearing rival) -35)))
  (else (circle left)))

(when (and (> (distance rival) 22) (< (heat) 45))
  (boost (+ (bearing rival) -25)))

(when (and (< (off-aim) 25) (< (heat) 75))
  (fire right-arm (lead))
  (when (< (heat) 40) (fire left-shoulder)))

; Something is coming. Be somewhere else.
(when (< (or (distance missile) 99) 9) (jump))
