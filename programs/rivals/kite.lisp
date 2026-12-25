; KITE, by Sable
; Far away is a direction.

(define too-close 24)

(cond
  ((< (distance wall) 7)     ; run along the wall, not into it
   (move (+ (bearing wall) 100)))
  ((< (distance rival) too-close) (retreat))
  (else (circle right)))

; When they catch up, leave.
(when (and (< (distance rival) 12) (ready? boosters))
  (boost (+ (bearing rival)
            (if (< (distance wall) 16) 50 back))))

; Mostly the shoulder. The hand only when it is cold.
(when (and (< (off-aim) 25) (< (heat) 65))
  (fire left-shoulder)
  (when (< (heat) 4) (fire right-arm)))
