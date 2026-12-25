;; mech: hauler turtle tower auto seeker none burst eye fan cell brass solo scope
; Lightning reaches 16 metres, and there is nothing to drink in a
; shell.
(cond
  ((> (distance rival) 24) (move (+ (bearing rival) 15)))
  ((< (distance rival) 8) (move (+ (bearing rival) 110)))
  (else (circle right)))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 70))
  (fire))
(when (and (< (off-aim) 25) (< (heat) 75)) (fire left-shoulder))
