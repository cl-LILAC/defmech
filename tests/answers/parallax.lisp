;; parts: missile bat fins brass survey sorter
; It needs a clear line for a moment. Only give it one when your own shot is ready.
(cond ((not (ready? rack)) (move (beyond pillar rival 4)))
      ((> (distance rival) 24) (move (+ (bearing rival) 35)))
      (else (circle right)))
(when (> (off-aim) 40) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 13) (< (heat) 60) (clear? rival)) (fire))
(when (and (< (off-aim) 25) (< (heat) 45) (clear? rival)) (launch))
