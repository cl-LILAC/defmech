;parts: turtle mines flicker fins
(if (> (distance rival) 20) (advance) (retreat)) (move (+ (bearing rival) 46)) (when (< (heat) 45) (launch)) (when (and (< (heat) 57) (< (off-aim) 10)) (fire)) (when (and (< (heat) 85) (< (off-aim) 30)) (fire))
