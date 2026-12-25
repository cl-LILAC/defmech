;; mech: walker steel lance carbine decoy tank comet lens fan dynamo tin solo
; It jumps at every launch and every hit, and then its boosters are spent. Keep hitting.
(if (> (distance rival) 30) (move (+ (bearing rival) 50)) (circle left))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 90)) (fire))
(when (< (distance rival) 12) (fire left-shoulder))
