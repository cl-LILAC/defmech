;; mech: treads sink laser auto snare swarm flicker hound fins coil glass solo survey scope
; It sees 35 metres. Its mines and its doorstep are the danger, so
; stay away from both.
(cond
  ((> (distance rival) 18) (move (+ (bearing rival) 50)))
  ((< (distance rival) 12) (move (+ (bearing rival) 135)))
  (else (circle right)))
(when (< (distance rival) 8) (dodge left))
(when missile (fire right-arm missile))
(when (and (< (off-aim) 25) (< (distance rival) 13) (< (heat) 80))
  (fire))
(when (and (< (off-aim) 25) (< (heat) 75)) (fire left-shoulder))
