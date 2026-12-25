;parts: springer foil flicker flush
(move (+ (bearing rival) 135)) (if (> (distance rival) 11) (advance) (move (+ (bearing rival) 60))) (when (> (heat) 45) (vent)) (when (< (heat) 75) (fire)) (boost right) (when (and (< (heat) 59) (< (off-aim) 10)) (fire))
