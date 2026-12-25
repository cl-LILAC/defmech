;; mech: walker steel auto buckler mortar missile comet eye fan cell tin solo
; Light cannot be dodged, but it can be caught on a shield until the tank is empty.
(cond ((> (distance rival) 24) (move (+ (bearing rival) 35)))
      ((< (distance rival) 6) (move (+ (bearing rival) 150)))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (heat) 80)) (fire))
