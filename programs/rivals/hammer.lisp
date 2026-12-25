; HAMMER, by Bo
; Six pellets. They all have to land. So: closer.

(define in-reach 12)

(if (> (distance rival) 6)
    (advance)
    (circle right))

; Too far to walk? Do not walk. And do not come straight at them.
(when (and (< 13 (distance rival) 34)
           (< (heat) 60))
  (boost (+ (bearing rival)
            (if (> (distance rival) 20) 40 0))))

(when (and (< (distance rival) in-reach)
           (< (off-aim) 22)
           (< (heat) 82))
  (fire right-arm))
