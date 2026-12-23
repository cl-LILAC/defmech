; ORBIT gets in close, then runs rings around you.

(cond
  ((> distance 13) (advance))
  (else            (circle left)))

(when (and (< off-aim 25) (< heat 70))
  (fire))
