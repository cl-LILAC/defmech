; ORBIT gets in close, then runs rings around you.

(define (lined-up?) (< (off-aim) 25))

(cond
  ((> (distance rival) 13) (advance))
  (else                    (circle left)))

(when (and (lined-up?) (< (heat) 70))
  (fire))
