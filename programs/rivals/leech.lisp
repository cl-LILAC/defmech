; LEECH, by Mire
; You brought all that energy. It would be rude not to share.

(cond
  ((> (distance rival) 10) (advance))
  (else (circle left)))

(when (and (> (distance rival) 14) (< (heat) 50)) (boost rival))

(when (and (< (distance rival) 16) (< (off-aim) 25) (< (heat) 80))
  (fire right-arm))

; The other hand is for when there is nothing left to drink.
(when (and (< (off-aim) 25)
           (< (heat) (if (< (energy rival) 30) 85 45)))
  (fire left-arm))
