;; mech: walker steel scatter carbine mortar missile burst eye fan cell tin solo
; The shield is in front of it. A bomb comes down from above.
(circle left)
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 45)) (fire))
(when (and (< (off-aim) 25) (< (heat) 75)) (fire left-shoulder))
