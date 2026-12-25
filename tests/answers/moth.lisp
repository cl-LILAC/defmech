;; mech: skater scatter
; It only knows how to answer missiles. Bring none, and go in at an angle.
(cond ((> (distance rival) 18) (move (+ (bearing rival) 50))) (else (circle right)))
(when (> (off-aim) 40) (dodge right))
(when (and (< (off-aim) 25) (< (heat) 45)) (fire right-arm))
