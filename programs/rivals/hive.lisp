; HIVE, by Juniper
; Four at a time. While they dance, I sting.

(define (near? m) (< (distance m) 9))

(define danger (find near? missiles))

(cond
  ((> (distance rival) 34) (advance))
  ((< (distance rival) 16) (move (+ (bearing rival) 130)))
  (else (circle left)))

(when danger (dodge right))

(when (and (< (off-aim) 28) (< (heat) 60)) (launch))

(when (and (< (off-aim) 25) (< (heat) 55))
  (fire))
