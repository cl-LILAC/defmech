;; mech: skater foil auto hand missile none hop bat flush cell brass solo sorter survey
; One of its hands is busy with every missile. Keep that hand busy.
(cond
  ((> (distance rival) 18) (move (+ (bearing rival) 50)))
  (else (circle left)))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 90) (clear? rival))
  (fire))
