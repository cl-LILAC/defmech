; TWITCH, by Pip
; Was that you? Was that a missile? I am ready. I think I am ready.

(cond
  ((> (distance rival) 12) (move (+ (bearing rival) -40)))
  (else (circle right)))

(when (and (< (off-aim) 25) (< (heat) 80)) (fire))

; A small computer thinks fast. Fast enough to jump a missile,
; and to catch anyone who backs away.
(cond ((< (or (distance missile) 99) 9) (jump))
      ((> (distance rival) 18) (boost rival)))

; The reflexes think faster.
(on hit (when (< (heat) 50) (dodge right)))
(on loss (retreat))
