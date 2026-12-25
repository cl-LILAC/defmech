;parts: treads slab scatter mines burst hound fins tin
(cond ((< (distance wall) 6) (move (+ (bearing wall) 90)))
      ((> (distance rival) 4) (advance))
      (else (retreat)))
(fire cannon)
(fire rack)
