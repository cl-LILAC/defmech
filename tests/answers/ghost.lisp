;; mech: walker cage scatter carbine none missile burst eye fan cell brass solo
; It cannot be seen until it is 28 metres away, so do not go looking. Let it come, and keep it at 13.
(cond ((> (distance rival) 14) (move (+ (bearing rival) 35)))
      ((< (distance rival) 12) (move (+ (bearing rival) 135)))
      (else (circle right)))
(when (and (< (off-aim) 25) (< (distance rival) 13) (< (heat) 70)) (fire))
