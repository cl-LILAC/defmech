;; mech: walker cage buckler auto missile mortar burst eye fan cell brass solo
; It aims where you are going and backs away slowly. Go in under the rail, behind a shield.
(cond ((> (distance rival) 12) (move (+ (bearing rival) 15))) (else (circle left)))
(when (< (distance rival) 8) (dodge left))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 45)) (fire))
