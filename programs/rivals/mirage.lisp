; MIRAGE, by Faye
; One of us is real. Take your time.

(define (lead)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 75)))

(cond
  ((< (distance wall) 6) (circle left))
  ((< (distance rival) 16) (move (+ (bearing rival) 150)))
  ((> (distance rival) 36) (move (+ (bearing rival) 35)))
  (else (circle left)))

; Leave a light on, and step away from it.
(when (< (distance rival) 40) (fire left-shoulder))

(when (< (or (distance missile) 99) 9) (jump))

(when (and (< (off-aim) 25) (< (heat) 70))
  (fire right-arm (lead))
  (fire right-shoulder))
