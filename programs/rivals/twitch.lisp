; TWITCH, by Pip
; Was that you? Was that a missile? I am ready. I think I am ready.

(cond
  ((> (distance rival) 12) (advance))
  (else (circle right)))

(when (< (off-aim) 25) (fire))

; A small computer thinks fast. The reflexes think faster.
(on launch (dodge left))
(on hit (dodge right))
