;; mech: walker cage auto buckler mortar none comet eye fan cell brass solo
; Its missiles are caught on the shield. Stay at 22 metres, where the beacon is never the nearer one.
(cond ((> (distance rival) 24) (move (+ (bearing rival) 50)))
      ((< (distance rival) 20) (move (+ (bearing rival) 135)))
      (else (circle right)))
(when (and (< (off-aim) 25) (< (heat) 45)) (fire))
