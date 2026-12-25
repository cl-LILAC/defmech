; ANVIL, by Marl
; I do not dodge. I wrote one word and I use it a lot.

(macro (steady limit order)
  (when (and (< (off-aim) 28) (< (heat) limit)) order))

(cond
  ((> (distance rival) 18) (advance))
  ((< (distance rival) 10) (retreat))
  (else (circle left)))

(steady 90 (fire))
(steady 70 (launch))

; Nobody leans on me for long.
(when (and (< (distance rival) 9) (< (heat) 60))
  (boost (+ (bearing rival) 110)))
