;; mech: hauler steel pulse arc swarm cluster afterburner spider bellows coil brass solo scope survey
; It dodges shells. Light arrives at once.
(cond
  ((not (ready? right-arm)) (move (beyond pillar rival 4)))
  ((> (distance rival) 14) (move (+ (bearing rival) -35)))
  (else (circle right)))
(when (< (distance missile) 10) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 60))
  (fire))
(when (< (distance rival) 12) (fire left-shoulder))
