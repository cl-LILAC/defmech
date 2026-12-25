;; mech: springer steel carbine buckler none mortar flicker hound flush cell tin solo
; Four small missiles, and a shield does not care how many. Bomb it from close by.
(cond ((> (distance rival) 14) (move (+ (bearing rival) 15)))
      ((< (distance rival) 8) (move (+ (bearing rival) -140)))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 80)) (fire))
