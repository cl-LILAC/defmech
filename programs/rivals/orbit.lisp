; ORBIT, by Wren
; Get in close, then run rings around them. Everyone turns too slowly.

(define (lined-up?) (< (off-aim) 25))

(cond
  ((> (distance rival) 13) (advance))
  (else                    (circle left)))

(when (and (lined-up?) (< (heat) 50))
  (fire right-arm))
