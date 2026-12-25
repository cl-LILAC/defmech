;; mech: springer steel arc buckler missile none flicker lens flush cell brass squire
; It steals whatever worked last. Lightning takes its energy, and then nothing it stole works.
(cond ((> (distance rival) 12) (move (+ (bearing rival) 15)))
      ((< (distance rival) 6) (move (+ (bearing rival) 135)))
      (else (circle left)))
(when (> (off-aim) 40) (dodge right))
(when (> (heat) 75) (vent))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 90)) (fire))
