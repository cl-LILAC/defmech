;; mech: treads slab rail hand swarm none comet hound flush cell tin solo memory
; Its bombs land where you were going. A rail from far away never
; goes anywhere.
(cond
  ((> (distance rival) 24) (move (+ (bearing rival) 35)))
  ((< (distance rival) 8) (move (+ (bearing rival) 150)))
  (else (circle right)))
(when (> (off-aim) 40) (dodge right))
(when (< (distance missile) 12) (jump))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 45))
  (fire))
(when (< (distance rival) 12) (fire left-shoulder))
