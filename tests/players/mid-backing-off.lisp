;mech: walker cage auto buckler missile burst eye fan dynamo tin
(cond ((< (distance wall) 6) (move (+ (bearing rival) 70)))
      (else (move (+ (bearing rival) 130))))
(when (< (distance rival) 14) (dodge left))
(when (< (heat) 70) (fire right-arm) (fire left-shoulder))
