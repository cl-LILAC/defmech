; DUET, by Ada and Bo
; You walk, I shoot. No, you shoot. Fine, we both shoot.

; Ada walks, ten times a second.
(cond
  ((< (distance wall) 6) (circle left))
  ((> (distance rival) 20) (advance))
  ((< (distance rival) 12) (retreat))
  (else (circle (if (< (mod (clock) 240) 120) left right))))

; Bo shoots, thirty times a second.
(second
  (when (and (< (off-aim) 25) (< (heat) 80))
    (fire right-arm)
    (fire left-arm)
    (fire left-shoulder)))
