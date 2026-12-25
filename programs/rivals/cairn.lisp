; CAIRN, by Mott
; Stand still a moment. It is on its way.

; A bomb is in the air for a second and a half.
(define (landing)
  (spot rival (course rival) (/ (* (speed rival) 3) 2)))

(cond
  ((< (distance wall) 6) (circle left))
  ((< (distance rival) 18) (move (+ (bearing rival) 150)))
  ((> (distance rival) 38) (move (+ (bearing rival) 30)))
  (else (circle left)))

(when (< (or (distance missile) 99) 9) (jump))

; The big one for where they will be. The wide one for where
; they might be instead.
(when (< (heat) 60) (fire left-shoulder (landing)))
(when (< (heat) 45) (fire right-shoulder (landing)))
(cond
  ((< (or (distance missile) 99) 30) (fire right-arm missile))
  ((and (< (off-aim) 25) (< (heat) 75) (< (distance rival) 40))
   (fire right-arm
         (spot rival (course rival)
               (/ (* (speed rival) (distance rival)) 80)))))
