; DUET, by Ada and Bo
; You walk, I shoot. No, you shoot. Fine, we both shoot.

(define (lead)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 80)))

; Ada walks, ten times a second.
(cond
  ((< (distance wall) 6) (circle left))
  ((> (distance rival) 16) (move (+ (bearing rival) 40)))
  ((< (distance rival) 9) (move (+ (bearing rival) 150)))
  (else (circle left)))

(when (> (distance rival) 24) (boost (+ (bearing rival) 30)))

; Bo shoots, thirty times a second: at missiles first.
(second
  (cond
    (missile (fire left-arm missile))
    ((and (< (off-aim) 25) (< (heat) 85)) (fire left-arm (lead))))
  (when (and (< (off-aim) 25) (< (heat) 70))
    (fire right-arm (lead))
    (fire left-shoulder)))
