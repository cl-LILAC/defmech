;mech: rail missile comet oracle sorter
(circle right) (if (> (distance rival) 20) (advance) (move (+ (bearing rival) 45))) (when (and (< (heat) 65) (< (off-aim) 10)) (fire right-arm)) (when (and (< (heat) 85) (< (off-aim) 30)) (fire right-arm)) (when (< (heat) 75) (fire right-arm))
