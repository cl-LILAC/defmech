; Your first program. It runs from the top, 30 times a second.
; Turning to face the rival is automatic.

(cond
  ((> (distance rival) 12) (advance))
  (else                    (circle left)))

(fire)
