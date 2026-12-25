;; mech: skater missile
; Two guns, one dial. Keep cool, stay out wide and let it cook.
(cond ((> (distance rival) 30) (advance))
      ((< (distance rival) 6) (move (+ (bearing rival) 150)))
      (else (circle left)))
(when (and (< (off-aim) 25) (< (heat) 45)) (fire))
