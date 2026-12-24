; HAMMER, by Bo
; Six pellets. They all have to land. So: closer.

(define in-reach 11)

(if (> (distance rival) 6)
    (advance)
    (circle right))

; Too far to walk? Do not walk.
(when (and (< 14 (distance rival) 26)
           (< (heat) 55))
  (boost rival))

(when (and (< (distance rival) in-reach)
           (< (off-aim) 20)
           (< (heat) 80))
  (fire))
