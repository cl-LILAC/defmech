; RAMPART, by Brick
; I am not in your way. You are in mine.

; The wall goes first. Circling left keeps it between us.
(cond
  ((> (distance rival) 16) (move (+ (bearing rival) -30)))
  (else (circle left)))

(when (< (or (distance missile) 99) 7) (dodge left))

; A slug to push them back, and something to follow them.
(when (and (< (off-aim) 25) (< (heat) 80))
  (fire right-arm
        (spot rival (course rival)
              (/ (* (speed rival) (distance rival)) 69))))
(when (and (< (off-aim) 30) (< (heat) 55))
  (fire left-shoulder))
