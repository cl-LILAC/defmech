; AWL, by Needle
; Shields are a kind of optimism.

(define (near-missile) (< (or (distance missile) 99) 26))
(define (lead)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) 126)))

; Keep the thick side to them, at a distance where nothing hurries.
(cond
  ((< (distance wall) 6) (move (+ (bearing rival) 70)))
  ((< (distance rival) 16) (retreat))
  ((> (distance rival) 30) (move (+ (bearing rival) 35)))
  (else (circle right)))

; Anyone who gets round the side has to be thrown off again.
(when (and (> (off-aim) 35) (< (heat) 60)) (dodge left))

; The wide gun is for missiles. The thin one goes through anything.
(cond
  ((near-missile) (fire left-arm missile))
  ((and (< (off-aim) 20) (< (distance rival) 28) (< (heat) 70))
   (fire left-arm)))
(when (and (< (off-aim) 12) (< (heat) 75) (> (energy) 12))
  (fire right-arm (lead)))
