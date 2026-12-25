;; mech: skater steel scatter hand mortar missile burst eye fan cell tin solo
; Lightning reaches 16 metres. Stay out of it, and it has nothing to drink.
(cond ((> (distance rival) 14) (move (+ (bearing rival) 50)))
      ((< (distance rival) 8) (move (+ (bearing rival) 135)))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (heat) 60)) (fire))
