;mech: strider brandt-shade torch lumen-torch lumen-decoy seeker brandt-hop kestrel-owl trickle brandt-cell prism page dice survey memory
(fire right-arm (spot rival (course rival) (/ (* (speed rival) (distance rival)) 100))) (if (> (distance rival) 18) (advance) (circle left)) (if (> (distance rival) 24) (advance) (circle left)) (fire right-arm) (if (> (distance rival) 8) (advance) (retreat))
