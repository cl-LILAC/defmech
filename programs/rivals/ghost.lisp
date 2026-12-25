; GHOST, by Nil
; You are looking at where I was. I like that in a rival.

(cond
  ((> (distance rival) 30) (move (+ (bearing rival) 55)))
  ((> (distance rival) 5) (advance))
  (else (circle right)))

(when (and (< 8 (distance rival) 20) (ready? boosters)) (boost rival))

(when (and (< (off-aim) 25) (< (distance rival) 22) (< (heat) 80))
  (fire))
