;; parts: missile hound brass
(cond ((< (distance mine) 6) (move (+ (bearing mine) back))) ((< (distance rival) 22) (move (+ (bearing rival) 140))) (else (circle right)))
(when (and (< (off-aim) 25) (< (heat) 70)) (fire) (launch))
