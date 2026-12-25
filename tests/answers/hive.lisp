;; mech: springer slab missile
; Its missiles need room. Give it none.
(cond ((> (distance rival) 12) (move (+ (bearing rival) -35))) (else (circle left)))
(when (> (off-aim) 40) (dodge right))
(when (and (< (off-aim) 25) (< (heat) 60)) (fire right-arm))
