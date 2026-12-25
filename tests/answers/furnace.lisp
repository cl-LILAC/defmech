;; mech: walker steel auto hand none none burst eye fan cell tin solo
; It runs hot. Keep moving and let it cook itself.
(cond
  ((> (distance rival) 30) (move (+ (bearing rival) -35)))
  (else (circle left)))
(when (> (off-aim) 40) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 60))
  (fire))
