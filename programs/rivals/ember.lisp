; EMBER, by Cinder
; Come closer. It is cold out there.

(cond
  ((> (distance rival) 9) (move (+ (bearing rival) 30)))
  (else (circle right)))

; Nobody walks into a fire. I have to bring it.
(when (and (> (distance rival) 13) (< (heat) 60)) (boost rival))

; Flame for whoever is close. It heats them faster than it heats me.
(when (and (< (off-aim) 28) (< (distance rival) 13)) (fire right-arm))

; And something small, to hurry a rival that has stopped moving.
(when (and (< (off-aim) 25) (< (heat) (if (> (heat rival) 80) 90 60)))
  (fire left-arm))
