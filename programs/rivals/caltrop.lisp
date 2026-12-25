; CALTROP, by Nettle
; Nobody ever looks down.

; A bomb is in the air for a second and a half.
(define (landing)
  (spot rival (course rival) (/ (* 3 (speed rival)) 2)))

(cond
  ; It has stopped running.
  ((< (speed rival) 3) (move (spot rival back 7)))
  (else (move (spot rival (course rival) 6))))     ; get in its way

; Mines where they will step, bombs where they are going.
(when (< (distance rival) 12) (fire left-shoulder))
(when (< (heat) 60) (fire right-shoulder (landing)))

(when (and (< (distance rival) 16) (< (off-aim) 25) (< (heat) 75))
  (fire right-arm))

; Something is coming. Be somewhere else.
(when (< (or (distance missile) 99) 9) (jump))
