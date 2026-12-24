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
