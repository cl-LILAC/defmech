;mech: skater steel auto none burst eye fan tin survey
(define (side) right)
(define (cool?) (< (heat) 75))
(cond ((> (distance rival) 14) (advance))
      ((< (distance rival) 8) (retreat))
      (else (circle right)))
(when (and (cool?) (< (off-aim) 25)) (fire right-arm))
