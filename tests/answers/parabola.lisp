;; mech: skater missile
; It bombs the place you are walking to. Come in on a curve, then jump at it.
(cond ((> (distance rival) 18) (move (+ (bearing rival) 35)))
      ((< (distance rival) 6) (move (+ (bearing rival) 110)))
      (else (circle left)))
(when (< 14 (distance rival) 30) (boost rival))
(when (< (off-aim) 25) (fire))
