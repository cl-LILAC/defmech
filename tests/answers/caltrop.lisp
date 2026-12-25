;; mech: skater steel lance hand none missile burst eye fan cell tin solo
; It wants you to come and step on things. Stay out wide, and keep moving.
(cond ((> (distance rival) 18) (move (+ (bearing rival) 35)))
      ((< (distance rival) 6) (move (+ (bearing rival) 135)))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (heat) 60)) (fire))
