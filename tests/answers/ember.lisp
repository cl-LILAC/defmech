;; mech: walker cage pick buckler snare seeker flicker hound flush cell brass solo sorter survey
; Flame reaches 12 metres. Stay past that and let it come.
(cond
  ((> (distance rival) 30) (move (+ (bearing rival) -35)))
  (else (circle right)))
(when (< 14 (distance rival) 30) (boost rival))
(when (< (distance missile) 10) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 60))
  (fire))
(when (< (distance rival) 12) (fire left-shoulder))
