;;;; The rivals. Beating two of a group opens the next. A beaten rival hands over
;;;; its program and some of its parts.
(defpackage :defmech.ladder
  (:use :cl) (:local-nicknames (:p :defmech.parts) (:sp :defmech.space))
  (:export :rival :rival-id :rival-name :rival-pilot :rival-group :rival-arena :rival-mood :rival-build :rival-prizes :rival-says :rival-yields :rival-paint :rival-hint :rival-targets :rival-text :make-card :card-p
           :+rivals+ :+groups+ :find-rival :open-p :owned :reachable))
(in-package :defmech.ladder)

(defstruct rival id name pilot group arena mood build prizes says yields paint* text) ; PAINT* and TEXT are for cards
(defun build-from (ids)
  (let ((build p:+basic+))
    (dolist (id ids build) (setf build (if (eq :chip (p:part-slot (p:find-part id))) (p:fit-chip build id) (p:fit build id))))))
(defparameter +groups+ '("The yard" "The works" "The towers" "The cellar"))
;; Colours: body, trim, frame, eye, flame.
(defparameter +paints+
  '(("orbit" (232 92 54) (96 84 92) (66 58 66) (255 214 90) (255 150 70)) ("hammer" (214 168 58) (70 66 70) (58 54 58) (255 96 70) (255 190 80))
    ("kite" (226 226 230) (214 74 78) (78 84 98) (110 200 255) (140 190 255)) ("moth" (118 150 138) (222 214 180) (54 62 66) (255 240 150) (170 255 200))
    ("lurker" (84 104 76) (52 58 52) (44 50 46) (200 255 120) (190 230 120)) ("furnace" (120 52 44) (232 140 52) (48 40 42) (255 170 60) (255 120 40))
    ("parallax" (72 110 178) (232 232 220) (52 58 76) (255 120 120) (130 200 255)) ("hive" (240 186 60) (44 40 44) (62 54 48) (255 90 60) (255 210 90))
    ("anvil" (112 118 128) (74 78 86) (52 54 60) (255 230 140) (255 170 90)) ("magpie" (52 54 74) (236 236 240) (40 42 56) (120 255 230) (120 230 220))
    ("echo" (176 92 168) (88 200 196) (62 48 78) (130 255 250) (220 140 255)) ("eval" (30 44 38) (60 255 140) (22 30 28) (120 255 170) (90 255 150))))
(defun rival-paint (rival)
  "RIVAL's colours, as DEFMECH.LOOK wants them."
  (loop for key in '(:main :trim :dark :eye :flame) for colour in (rest (or (rival-paint* rival) (assoc (rival-id rival) +paints+ :test #'string=))) append (list key colour)))
;; What a rival lets slip after beating a player twice. It should point at the way
;; through without giving the program.
(defparameter +hints+
  '(("orbit" "You go left, I go left, and nobody can aim. One of us could turn round.")
    ("hammer" "My pellets give up after twenty metres. I would be sad if you knew that.")
    ("kite" "I walk back as fast as you walk forward. Good thing you never use those boosters.")
    ("moth" "Missiles I can hear coming. Little shells, not so much.")
    ("lurker" "I only look out when my missile is ready. Please do not be standing there.")
    ("furnace" "Come closer, stay in front of me. Never move sideways. That is how I like it.")
    ("parallax" "I can only aim along a line. Turning corners would be cheating.")
    ("hive" "My missiles need room to turn. Stand back a little, would you?")
    ("anvil" "My missiles want distance and my treads want time. Nobody ever stays close and gives me neither.")
    ("magpie" "The shinies stay where I dropped them. You keep walking there. Why?")
    ("echo" "I only change my mind when it hurts a lot at once. Little hurts I do not write down.")
    ("eval" "LONG RANGE MODEL: LOADED. SHORT RANGE MODEL: RUN AWAY.")))
;; Something to aim for after a win: words, weight, and tenths of a second to win on average.
(defparameter +targets+
  '(("orbit" 2 45 90)
    ("hammer" 1 45 120)
    ("kite" 3 70 150)
    ("moth" 3 60 155)
    ("lurker" 7 75 295)
    ("furnace" 1 55 125)
    ("parallax" 3 80 225)
    ("hive" 3 45 175)
    ("anvil" 3 50 150)
    ("magpie" 5 85 285)
    ("echo" 15 90 350)
    ("eval" 30 65 285)))
(defun rival-targets (rival) (rest (assoc (rival-id rival) +targets+ :test #'string=)))
(defun rival-hint (rival) (second (assoc (rival-id rival) +hints+ :test #'string=)))
;; Mood is the light in the arena. SAYS is before the fight and YIELDS after losing.
(defparameter +rivals+
  (mapcar
   (lambda (e) (destructuring-bind (id pilot group arena mood ids prizes says yields) e
                 (make-rival :id id :name (string-upcase id) :pilot pilot :group group :arena arena :mood mood :build (build-from ids)
                             :prizes prizes :says says :yields yields)))
   '(("orbit" "Wren" 0 "yard" :dusk () ("skater" "survey")
      "Everyone starts with me. Everyone goes left."
      "You went the other way. Took you long enough.")
     ("hammer" "Bo" 0 "gate" :noon ("scatter" "brass") ("scatter" "brass")
      "Come here. I only want to show you something."
      "Ah. You kept your distance. Rude.")
     ("kite" "Sable" 0 "flat" :dawn ("missile" "comet") ("missile" "comet")
      "You will not touch me, and I will not stop shooting."
      "The wall. It is always the wall.")
     ("moth" "Ilse" 1 "ring" :night ("hound" "springer" "flicker" "missile" "brass") ("hound" "springer" "flicker")
      "Do throw something at me."
      "I was watching your hands and not your feet.")
     ("lurker" "Tamsin" 1 "grove" :fog ("bat" "brass" "survey" "sorter" "missile") ("bat" "sorter")
      "I am not here."
      "All right. I was here.")
     ("furnace" "Ruk" 1 "gate" :ember ("slab" "fins" "brass") ("slab" "fins" "flush")
      "You will melt before I do."
      "Hm. Warm in here.")
     ("parallax" "Odile" 2 "spine" :noon ("rail" "brass" "memory" "survey" "slab") ("rail" "memory")
      "I do not aim at you. I aim at where you will be."
      "You were not where you were going to be.")
     ("hive" "Juniper" 2 "yard" :dawn ("swarm" "glass" "sorter" "survey" "oracle") ("swarm" "glass" "foil")
      "One is a gift. Four is a conversation."
      "You counted. Nobody counts.")
     ("anvil" "Marl" 2 "flat" :storm ("treads" "turtle" "missile" "brass" "macro" "survey" "oracle") ("treads" "turtle" "macro")
      "Walk around me. Go on. See if there is a soft side."
      "There was no soft side. You just kept hitting.")
     ("magpie" "Pim" 3 "grove" :dusk ("mines" "glass" "dice" "memory" "survey" "flicker" "oracle" "fins") ("mines" "dice")
      "Mind your step! No, not that one."
      "Now who is going to pick all these up?")
     ("echo" "Ash" 3 "ring" :night ("oracle" "glass" "memory" "sorter" "survey" "missile" "flush" "turtle") ("oracle")
      "Do that again. I was not ready. Now I am."
      "I remember every one of them. I will remember this one too.")
     ("eval" "nobody" 3 "spine" :void ("obsidian" "macro" "memory" "sorter" "survey" "dice" "oracle" "flush" "rail" "swarm" "treads" "slab") ("obsidian")
      "NO PILOT FOUND. EVALUATING."
      "=> NIL"))))
(defun make-card (name build text)
  "A rival out of a file. Its place, light and colours follow from its name, so it always looks the same."
  (let* ((n (reduce (lambda (a c) (mod (+ (* 31 a) (char-code c)) 65521)) name :initial-value 7)) (stage (nth (mod n 12) +rivals+)))
    (make-rival :id (format nil "card/~a" name) :name (string-upcase name) :pilot "A card" :group 0 :arena (rival-arena stage) :mood (rival-mood stage)
                :build build :prizes '() :says "" :yields "" :paint* (nth (mod (floor n 12) 12) +paints+) :text text)))
(defun card-p (rival) (and (rival-text rival) t))
(defun find-rival (id) (find id +rivals+ :key #'rival-id :test #'string=))
(defun open-p (rival beaten)
  "True if a player who beat BEATEN, a list of ids, may fight RIVAL."
  (or (zerop (rival-group rival))
      (<= 2 (count-if (lambda (r) (and (= (rival-group r) (1- (rival-group rival))) (member (rival-id r) beaten :test #'string=))) +rivals+))))
(defun owned (beaten &optional extra)
  "Ids of every part a player has: the first mech, prizes and EXTRA."
  (remove-duplicates (append p:+basic+ extra (loop for r in +rivals+ when (member (rival-id r) beaten :test #'string=) append (rival-prizes r))) :test #'string=))
(defun reachable (rival)
  "Parts a player can have before fighting RIVAL."
  (owned (loop for r in +rivals+ when (< (rival-group r) (rival-group rival)) collect (rival-id r))))
