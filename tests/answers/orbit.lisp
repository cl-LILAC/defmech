;; mech:
(cond ((> (distance rival) 12) (advance)) (else (circle right)))
(when (and (< (off-aim) 25) (< (heat) 70)) (fire right-arm))
