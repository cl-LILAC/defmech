;; mech: treads cage hand rail snare plating hop hound fan cell tin solo sorter
; It turns like a house. Get near and stay beside it.
(cond
  ((> (distance rival) 18) (move (+ (bearing rival) 0)))
  ((< (distance rival) 12) (move (+ (bearing rival) 135)))
  (else (circle right)))
(when (< (distance missile) 10) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 80))
  (fire))
(when (and (< (off-aim) 25) (< (heat) 75)) (fire left-shoulder))
