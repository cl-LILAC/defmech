;; mech: walker cage auto laser missile tank comet eye fan cell brass solo
; At 30 metres the beacon is never the nearer one. A beam needs no time to arrive.
(if (> (distance rival) 30) (advance) (circle right))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 90)) (fire))
