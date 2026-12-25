; DUET, by Ada and Bo
; You walk, I shoot. No, you shoot. Fine, we both shoot.

; Ada walks, ten times a second.
(cond
  ((< (distance wall) 6) (circle left))
  ((> (distance rival) 16) (move (+ (bearing rival) 40)))
  ((< (distance rival) 9) (retreat))
  (else (circle (if (< (mod (clock) 240) 120) left right))))

(when (> (distance rival) 24) (boost rival))

; Bo shoots, thirty times a second: at missiles first.
(second
  (cond
    (missile (fire left-arm missile))
    ((and (< (off-aim) 25) (< (heat) 85)) (fire left-arm)))
  (when (and (< (off-aim) 25) (< (heat) 70))
    (fire right-arm)
    (fire left-shoulder)))
