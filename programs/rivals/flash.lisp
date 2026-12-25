; FLASH, by Rin
; Ten seconds. That is all I have ever needed.

; A beam goes where the radar says, and the radar guesses past 20 metres.
(cond
  ((< (distance wall) 6) (circle left))
  ((> (distance rival) 17) (move (+ (bearing rival) 25)))
  (else (circle right)))

(when (and (> (distance rival) 22) (ready? boosters))
  (boost (+ (bearing rival) 20)))

; Everything, at once, while there is anything.
(when (and (< (off-aim) 25) (< (distance rival) 24)) (fire))
