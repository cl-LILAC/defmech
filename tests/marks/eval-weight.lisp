;parts: skater foil mines flicker hound glass sorter memory
(when (and (< (heat) 55) (< (off-aim) 10)) (fire)) (when (< (distance missile) 16) (jump)) (if (> (distance rival) 14) (advance) (move (+ (bearing rival) 30)))
