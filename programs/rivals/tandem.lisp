; TANDEM, by Dee
; Two hands. It would be a waste to use one.

(define (threat) (and missile (< (distance missile) 30)))

; Where they will be when the shell gets there.
(define (lead)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 80)))

(cond
  ((< (distance wall) 6) (move (+ (bearing wall) 100)))
  ((> (distance rival) 16) (move (+ (bearing rival) 35)))
  ((< (distance rival) 9) (move (+ (bearing rival) 150)))
  (else (circle left)))

; Nobody backs away from both of us for long.
(when (and (> (distance rival) 24) (< (heat) 50))
  (boost (+ (bearing rival) 30)))

; One hand for whatever is coming. One for whoever sent it.
(cond
  ((threat) (fire left-arm missile))
  ((and (< (off-aim) 25) (< (heat) 85)) (fire left-arm (lead))))
(when (and (< (off-aim) 25) (< (heat) 70)) (fire right-arm (lead)))
