;;;; The rivals. Beating two of a group opens the next. A beaten rival hands over
;;;; its program and some of its parts.
(defpackage :defmech.ladder
  (:use :cl) (:local-nicknames (:p :defmech.parts) (:sp :defmech.space))
  (:export :rival :rival-id :rival-name :rival-pilot :rival-group :rival-arena :rival-mood :rival-build :rival-prizes :rival-says :rival-yields :rival-paint :rival-hint :rival-targets :rival-text :make-card :card-p
           :+rivals+ :+groups+ :find-rival :open-p :owned :reachable))
(in-package :defmech.ladder)

(defstruct rival id name pilot group arena mood build prizes says yields paint* text) ; PAINT* and TEXT are for cards
(defun build-from (ids)
  "The first mech with the parts IDS. The first thing for an arm goes on the right and the second on
the left; the first thing for a shoulder goes on the left and the second on the right."
  (let ((build p:+basic+) (arms '(:right-arm :left-arm)) (shoulders '(:left-shoulder :right-shoulder)) (n (length p:+slots+)))
    ;; A whole mech, slot by slot, is taken as it is.
    (when (and (>= (length ids) n) (equal (mapcar #'p:slot-kind p:+slots+) (mapcar (lambda (id) (p:part-slot (p:find-part id))) (subseq ids 0 n))))
      (return-from build-from (copy-list ids)))
    (dolist (id ids build)
      (setf build (case (p:part-slot (p:find-part id))
                    (:chip (p:fit-chip build id))
                    (:arm (p:fit build id (or (pop arms) :left-arm))) (:shoulder (p:fit build id (or (pop shoulders) :right-shoulder)))
                    (t (p:fit build id)))))))
(defparameter +groups+ '("The yard" "The docks" "The range" "The grid" "The fog" "The mill" "The works" "The towers" "The cellar"))
;; Colours: body, trim, frame, eye, flame.
(defparameter +paints+
  '(("orbit" (232 92 54) (96 84 92) (66 58 66) (255 214 90) (255 150 70)) ("hammer" (214 168 58) (70 66 70) (58 54 58) (255 96 70) (255 190 80))
    ("tandem" (68 140 150) (236 208 120) (50 62 70) (255 244 170) (150 230 255)) ("picador" (156 40 62) (238 222 190) (58 40 48) (255 210 120) (255 130 90))
    ("parabola" (150 132 96) (72 92 84) (62 56 50) (190 255 210) (255 200 120))
    ("scalpel" (232 238 236) (60 170 160) (70 86 90) (255 90 90) (140 255 240)) ("caltrop" (96 82 46) (210 190 60) (50 46 36) (255 230 90) (255 180 70))
    ("bulwark" (60 84 120) (196 176 120) (40 50 66) (255 240 190) (255 190 110))
    ("flash" (250 232 120) (250 250 250) (90 80 50) (140 230 255) (160 240 255)) ("leech" (70 110 70) (150 220 90) (40 52 44) (190 255 120) (150 255 160))
    ("turbine" (170 84 50) (90 96 108) (56 50 50) (255 200 120) (255 150 80))
    ("ghost" (52 58 70) (36 40 50) (30 32 40) (120 140 170) (150 170 210)) ("mirage" (214 170 120) (240 220 180) (110 80 60) (255 220 150) (255 190 120))
    ("static" (90 90 96) (150 150 156) (44 44 48) (240 240 255) (200 220 255))
    ("twitch" (236 96 150) (250 240 120) (70 40 60) (255 150 200) (255 200 120)) ("duet" (80 150 200) (230 120 70) (40 60 80) (160 220 255) (255 190 140))
    ("ponder" (120 100 80) (200 180 140) (60 50 44) (255 230 170) (230 200 150))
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
    ("tandem" "Two guns, twice the heat. I never look at the dial. Should I?")
    ("picador" "My spike is as long as it is. Walking backwards as fast as I walk forwards would be cowardly.")
    ("parabola" "I work out where you are walking to. People who never change their mind make it so easy.")
    ("scalpel" "Right hand, left shoulder, left hand, right shoulder. I am tidy. It does take me a while.")
    ("caltrop" "Everything I own lands at your feet. Feet that jump, or stay away, I cannot help.")
    ("bulwark" "My shield is on my left, and I turn slowly. I would rather you did not think about that.")
    ("flash" "I spend it all in the first ten seconds. After that I am mostly being brave.")
    ("leech" "Lightning does not reach far. And there is nothing to drink in a gun that throws metal.")
    ("turbine" "A reactor weighs what it weighs. Do not ask me to turn round quickly.")
    ("ghost" "Your radar loses me at 28 metres. Your ears do not need a radar, close up.")
    ("mirage" "The beacon is brighter than I am. To a plain radar, anyway.")
    ("static" "It is only loud from far away. Come close and you will see me perfectly well.")
    ("twitch" "I jump when you launch. I cannot help it. I jump when you launch.")
    ("duet" "One of us walks and one of us shoots. Take an arm, and one of us is out of work.")
    ("ponder" "I think six times a second. Much can happen in a sixth of a second, up close.")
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
  '(("orbit" 3 45 115)
    ("hammer" 2 50 75)
    ("tandem" 3 40 90)
    ("picador" 3 65 70)
    ("parabola" 5 50 105)
    ("scalpel" 8 105 815)
    ("caltrop" 3 40 95)
    ("bulwark" 8 65 110)
    ("flash" 99 99 999)
    ("leech" 99 99 999)
    ("turbine" 99 99 999)
    ("ghost" 99 99 999)
    ("mirage" 99 99 999)
    ("static" 99 99 999)
    ("twitch" 99 99 999)
    ("duet" 99 99 999)
    ("ponder" 99 99 999)
    ("kite" 3 55 175)
    ("moth" 5 45 115)
    ("lurker" 17 50 340)
    ("furnace" 2 50 120)
    ("parallax" 2 55 365)
    ("hive" 5 70 130)
    ("anvil" 5 60 155)
    ("magpie" 5 110 455)
    ("echo" 34 85 180)
    ("eval" 23 90 510)))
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
     ("tandem" "Dee" 1 "flat" :noon ("auto" "carbine" "brass") ("carbine")
      "One for you, and one more for you."
      "Both hands empty. I did not think that could happen.")
     ("picador" "Inez" 1 "ring" :dusk ("lance" "auto" "skater" "comet") ("lance")
      "Shooting is for people who are afraid to say hello."
      "You would not let me come close. I only wanted to talk.")
     ("parabola" "Quill" 1 "grove" :fog ("mortar" "oracle" "brass" "survey" "sorter") ("mortar")
      "A wall is only a wall if you think in straight lines."
      "You never stood where I was aiming. How did you know?")
     ("scalpel" "Vesna" 2 "flat" :dawn ("rail" "scope" "brass" "skater" "hound" "flicker") ("scope")
      "I do not fight mechs. I fight what they are holding."
      "You had more hands than I had time.")
     ("caltrop" "Nettle" 2 "yard" :dusk ("scatter" "mines" "mortar" "oracle" "brass" "survey" "treads" "slab" "fins") ("cage")
      "Nobody ever looks down."
      "You looked down.")
     ("bulwark" "Otto" 2 "gate" :noon ("auto" "buckler" "missile" "fins" "skater") ("buckler")
      "Knock all you like."
      "Round the side. Of course. There is always a side.")
     ("flash" "Rin" 3 "grove" :noon ("laser" "bank" "skater" "flicker") ("laser" "bank")
      "Why save any for later? There might not be a later."
      "There was a later. I had nothing left for it.")
     ("leech" "Mire" 3 "ring" :night ("arc" "auto" "skater" "dynamo" "tank") ("arc" "tank")
      "You brought all that energy. It would be rude not to share."
      "Metal. You threw metal at me. How old-fashioned.")
     ("turbine" "Sol" 3 "flat" :storm ("rail" "swarm" "reactor" "oracle" "glass" "survey" "treads") ("dynamo" "reactor")
      "It never stops turning. Neither do I."
      "Wound down. That is a first.")
     ("ghost" "Nil" 4 "grove" :night ("scatter" "lance" "shade" "skater" "flicker") ("shade")
      "You are looking at where I was. I like that in a rival."
      "Seen. How embarrassing.")
     ("mirage" "Faye" 4 "flat" :noon ("carbine" "missile" "decoy" "hound") ("decoy" "lens")
      "One of us is real. Take your time."
      "You picked the right one. Twice.")
     ("static" "Hiss" 4 "ring" :storm ("rail" "jammer" "missile" "lens" "treads" "dynamo") ("jammer")
      "Kssshhh. Sorry, were you trying to aim?"
      "You came close enough to hear me properly.")
     ("twitch" "Pip" 5 "flat" :noon ("carbine" "scatter" "quartz" "reflex" "skater" "flicker" "hound") ("quartz" "reflex")
      "Was that you? Was that a missile? I am ready. I think I am ready."
      "I did not even see that one. That is not fair.")
     ("duet" "Ada and Bo" 5 "grove" :dusk ("auto" "carbine" "missile" "squire" "dice" "fins" "hound") ("page" "squire")
      "You walk, I shoot. No, you shoot. Fine, we both shoot."
      "I told you to dodge. I told YOU to dodge.")
     ("ponder" "Old Tam" 5 "ring" :dusk ("rail" "mortar" "abacus" "survey" "oracle" "dynamo" "treads" "slab") ("abacus")
      "Let me think about that. No, do not rush me."
      "Hm. I had not finished thinking.")
     ("moth" "Ilse" 6 "ring" :night ("hound" "springer" "flicker" "missile" "brass") ("hound" "springer" "flicker")
      "Do throw something at me."
      "I was watching your hands and not your feet.")
     ("lurker" "Tamsin" 6 "grove" :fog ("bat" "brass" "survey" "sorter" "missile") ("bat" "sorter")
      "I am not here."
      "All right. I was here.")
     ("furnace" "Ruk" 6 "gate" :ember ("slab" "fins" "brass") ("slab" "fins" "flush")
      "You will melt before I do."
      "Hm. Warm in here.")
     ("parallax" "Odile" 7 "spine" :noon ("rail" "brass" "memory" "survey" "slab") ("rail" "memory")
      "I do not aim at you. I aim at where you will be."
      "You were not where you were going to be.")
     ("hive" "Juniper" 7 "yard" :dawn ("swarm" "glass" "sorter" "survey" "oracle") ("swarm" "glass" "foil")
      "One is a gift. Four is a conversation."
      "You counted. Nobody counts.")
     ("anvil" "Marl" 7 "flat" :storm ("treads" "turtle" "missile" "brass" "macro" "survey" "oracle") ("treads" "turtle" "macro")
      "Walk around me. Go on. See if there is a soft side."
      "There was no soft side. You just kept hitting.")
     ("magpie" "Pim" 8 "grove" :dusk ("mines" "glass" "dice" "memory" "survey" "flicker" "oracle" "fins") ("mines" "dice")
      "Mind your step! No, not that one."
      "Now who is going to pick all these up?")
     ("echo" "Ash" 8 "ring" :night ("oracle" "glass" "memory" "sorter" "survey" "missile" "flush" "turtle") ("oracle")
      "Do that again. I was not ready. Now I am."
      "I remember every one of them. I will remember this one too.")
     ("eval" "nobody" 8 "spine" :void ("obsidian" "macro" "memory" "sorter" "survey" "dice" "oracle" "flush" "rail" "swarm" "treads" "slab") ("obsidian")
      "NO PILOT FOUND. EVALUATING."
      "=> NIL"))))
(defun make-card (name build text)
  "A rival out of a file. Its place, light and colours follow from its name, so it always looks the same."
  (let* ((n (reduce (lambda (a c) (mod (+ (* 31 a) (char-code c)) 65521)) name :initial-value 7)) (stage (nth (mod n (length +rivals+)) +rivals+)))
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
