; HIVE, by Juniper
; Four at a time. While they dance, I sting.

(define (near? m) (< (distance m) 9))


(cond
  ((> (distance rival) 34) (move (+ (bearing rival) 40)))
  ((< (distance rival) 11) (move (+ (bearing rival) 130)))
  (else (circle left)))

(when (find near? missiles) (dodge right))

(when (and (< (off-aim) 28) (< (heat) 60)) (fire left-shoulder))

(when (and (< (off-aim) 25) (< (heat) 65))
  (fire right-arm))
