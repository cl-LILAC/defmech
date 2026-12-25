;; mech:
; It runs faster than legs can follow. Boosters can.
(advance)
(when (and (> (distance rival) 14) (< (heat) 45)) (boost rival))
(when (and (< (off-aim) 25) (< (heat) 70)) (fire right-arm))
