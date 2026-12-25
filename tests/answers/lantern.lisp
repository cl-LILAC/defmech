;; mech: hauler sink tower laser tank cluster hop hound bellows flywheel tin solo scope
; Its lights fool a radar. Get close enough to tell which one walks.
(cond
  ((> (distance rival) 30) (move (+ (bearing rival) 35)))
  ((< (distance rival) 8) (move (+ (bearing rival) 150)))
  (else (circle left)))
(when (< (distance rival) 8) (dodge left))
(when (< (distance missile) 12) (jump))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 80))
  (fire))
