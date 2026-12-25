; DROUGHT, by Sere
; First I take what you have. Then I use what I saved.

(cond
  ((< (distance wall) 6) (circle left))
  ((< (distance rival) 20) (move (+ (bearing rival) 140)))
  ((> (distance rival) 40) (move (+ (bearing rival) 30)))
  (else (circle left)))

; A mech with no energy cannot burst, cannot launch and cannot vent.
(when (and (< (off-aim) 20) (> (energy rival) 15))
  (fire left-arm))

; The pile makes almost nothing. Every beam has to be worth it.
(when (and (< (off-aim) 20) (> (energy) 40) (< (heat) 80))
  (fire right-arm))

; Something is coming. Be somewhere else.
(when (< (or (distance missile) 99) 9) (jump))
