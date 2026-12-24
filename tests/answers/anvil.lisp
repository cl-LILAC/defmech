;; parts: hound missile skater brass fins
(circle right)
(when (and missile (< (distance missile) 14)) (jump))
(if missile (fire cannon missile) (when (and (< (off-aim) 25) (< (heat) 70)) (fire)))
(when (< (heat) 70) (launch))
