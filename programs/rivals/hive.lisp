; HIVE, by Juniper
; Four at a time. While they dance, I sting.

(define (near? m) (< (distance m) 9))

; It is easy to sting a thing that goes round and round.
(define (ahead-of-it)
  (spot rival (course rival)
        (/ (* (min 11 (speed rival)) (distance rival)) 81)))

(cond
  ((> (distance rival) 34) (move (+ (bearing rival) 40)))
  ((< (distance rival) 16) (move (+ (bearing rival) 130)))
  (else (circle left)))

(when (find near? missiles) (dodge right))

(when (and (< (off-aim) 28) (< (heat) 60)) (fire left-shoulder))

(when (and (< (off-aim) 25) (< (heat) 65))
  (fire right-arm (ahead-of-it)))
