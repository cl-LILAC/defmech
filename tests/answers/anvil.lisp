;; parts: skater scatter comet flush brass sorter
; It aims where you will be if you go round. So go straight in and back out, with the scatter cannon.
(if (> (distance rival) 14) (advance) (move (+ (bearing rival) -140)))
(when (> (heat) 75) (vent))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 90)) (fire))
