;; parts: missile skater brass
(cond ((< (distance rival) 24) (move (+ (bearing rival) 140))) (else (circle right)))
(when (and (< (distance rival) 14) (< (heat) 70)) (dodge right))
(when (and (< (off-aim) 25) (< (heat) 65)) (launch) (fire))
