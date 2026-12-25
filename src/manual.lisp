;;;; The manual. Every word belongs to the part of the mech that provides it, so
;;;; a mech with other parts can offer other words.
(defpackage :defmech.manual
  (:use :cl) (:local-nicknames (:l :defmech.lang) (:x :defmech.text))
  (:export :entry :entry-words :entry-usage :entry-text :entry-example :entry-probe :entry-about
           :+entries+ :+shelves+ :lookup :word-at :completions :own-names))
(in-package :defmech.manual)

;; PROBE is a program whose value the manual shows for the moment on screen. ABOUT
;; is a program for the thing to point at in the arena.
(defstruct entry words usage text example probe about)
(defparameter +entries+
  (mapcar
   (lambda (e) (destructuring-bind (words usage text example &optional probe about) e
                 (make-entry :words words :usage usage :text text :example example :probe probe :about about)))
   '((("me") "me"
      "Your own mech. Most questions are about you unless you name someone else."
      "(when (> (distance me wall) 5) (retreat))" nil "me")
     (("rival") "rival"
      "The other mech. Anything you can ask about yourself, you can ask about it."
      "(move rival)" "(distance rival)" "rival")
     (("missile") "missile"
      "The nearest missile chasing you, or nil if there is none. A shell aimed at a missile bursts beside it."
      "(when missile (fire right-arm missile))" "(distance missile)" "missile")
     (("missiles") "missiles"
      "Every missile chasing you, nearest first."
      "(when (> (count missiles) 1) (jump))" "(count missiles)" "missile")
     (("mine") "mine"
      "Your rival's nearest mine, or nil. Mines arm after a moment and go off under a mech on the ground. Shoot them, jump them or stay away."
      "(when (< (distance mine) 6) (move (+ (bearing mine) back)))" "(distance mine)" "mine")
     (("mines") "mines"
      "Every mine your rival has laid, nearest first."
      "(when (> (count mines) 2) (fire right-arm mine))" "(count mines)" "mine")
     (("wall") "wall"
      "The nearest point of the arena wall."
      "(when (< (distance wall) 6) (move (spot wall (bearing wall me) 20)))" "(distance wall)" "wall")
     (("pillar") "pillar"
      "The nearest pillar. Pillars stop shells and missiles, so they are cover."
      "(move (beyond pillar rival 4))" "(distance pillar)" "pillar")
     (("pillars") "pillars"
      "Every pillar in this arena, nearest first."
      "(move (least (lambda (p) (distance p rival)) pillars))" "(count pillars)" "pillar")
     (("distance") "(distance thing)  (distance a b)"
      "Metres from you to a thing, or between two things. If the thing is not there, any test of its distance fails."
      "(when (< (distance rival) 12) (retreat))" "(distance rival)" "rival")
     (("bearing") "(bearing thing)  (bearing from to)"
      "Degrees you must turn to face a thing: 0 ahead, 90 right, -90 left. With two, how far the first must turn to face the second."
      "(when (> (abs (bearing rival me)) 90) (fire right-arm))" "(bearing rival)" "rival")
     (("height") "(height)  (height thing)"
      "Metres above the ground. A mech is only above 0 during a jump."
      "(when (> (height rival) 1) (fire right-arm))" "(height rival)" "rival")
     (("speed") "(speed)  (speed thing)"
      "Metres a second."
      "(when (< (speed rival) 3) (fire left-shoulder))" "(speed rival)" "rival")
     (("course") "(course)  (course thing)"
      "Which way a thing is travelling, in degrees from where it faces. Shells fly 81 metres a second, so this aims ahead."
      "(fire right-arm (spot rival (course rival) (/ (* (speed rival) (distance rival)) 81)))" "(course rival)" "rival")
     (("clear?") "(clear? thing)  (clear? a b)"
      "True if no pillar stands between you and a thing, or between two things."
      "(when (clear? rival) (fire right-arm))" "(clear? rival)" "rival")
     (("heat") "(heat)  (heat rival)"
      "From 0 to 100. At 100 a mech shuts down for 2.5 seconds and cannot turn. A fan cools it by 15 a second."
      "(when (< (heat) 70) (fire right-arm))" "(heat)" "me")
     (("energy") "(energy)  (energy rival)"
      "What the generator holds. Bursts, vents, missiles and beams take some, or do not happen. It comes back slower the more radar and computer you carry."
      "(when (> (energy) 40) (fire right-arm))" "(energy)" "me")
     (("seen?") "(seen? rival)"
      "Is your radar on it now? A radar has a range and a width, and reads far things a little wrong. A rival it has lost stays where it was last seen."
      "(when (seen? rival) (fire))" "(seen? rival)" "rival")
     (("armor") "(armor)  (armor rival)"
      "What is left of the body. A steel plate starts at 100, and the fight is over at 0. Hits on the body from behind take double."
      "(when (< (armor) (armor rival)) (retreat))" "(armor)" "me")
     (("legs" "body") "(armor legs)  (armor right-arm)"
      "Places a hit can land, like an arm or a shoulder. Each has armor of its own. What is shot off stops working, and on wrecked legs you crawl."
      "(when (< (armor legs) 20) (retreat))" "(armor legs)" "me")
     (("ready?") "(ready? part)"
      "True if a weapon, the boosters or the cooler can be used now. An empty hand or shoulder is never ready."
      "(when (ready? boosters) (boost right))" "(ready? boosters)" "me")
     (("move") "(move direction)"
      "Walk towards a thing, or at an angle from your nose. Sideways is fastest and backwards slowest."
      "(move (+ (bearing rival) 60))")
     (("turn") "(turn direction)"
      "Turn the body, about 47 degrees a second on plain legs. With no turn order you turn to your rival."
      "(when missile (turn missile))")
     (("ahead" "left" "right" "back") "ahead  left  right  back"
      "Names for the angles 0, -90, 90 and 180, measured from your nose. Add them to a bearing."
      "(move (+ (bearing rival) left))")
     (("boost") "(boost direction)  (boost up)"
      "A burst at three times running speed, or a jump. The heavier you are, the shorter the burst. Plain boosters take 16 heat and need 1.5 seconds on the ground between bursts."
      "(when (< (distance missile) 12) (boost up))")
     (("up") "(boost up)"
      "The one direction that is not an angle. Only boosters understand it."
      "(boost up)")
     (("boosters") "boosters"
      "The part behind boost. Ask whether it is ready."
      "(when (ready? boosters) (boost left))" "(ready? boosters)" "me")
     (("fire") "(fire)  (fire place)  (fire place direction)"
      "Shoot. With no place, everything you carry that is ready fires. With no direction it is at your rival. Weapons reach 30 degrees either side of your nose."
      "(when (< (off-aim) 25) (fire))")
     (("right-arm") "(fire right-arm)"
      "What your right hand holds. An autocannon fires three shells a second at 7.5 heat each, so firing nonstop overheats you."
      "(when (< (heat) 70) (fire right-arm))" "(ready? right-arm)" "me")
     (("left-arm") "(fire left-arm)"
      "What your left hand holds. Two guns make twice the heat, so give each its own rule."
      "(when (< (heat) 40) (fire left-arm))" "(ready? left-arm)" "me")
     (("left-shoulder") "(fire left-shoulder)"
      "What sits on your left shoulder. Missiles follow a rival they were aimed at, and otherwise fly straight. Mines drop where you stand."
      "(when (clear? rival) (fire left-shoulder))" "(ready? left-shoulder)" "me")
     (("right-shoulder") "(fire right-shoulder)"
      "What sits on your right shoulder. A mortar bomb comes down on the place you named, a second or two later."
      "(when (> (distance rival) 12) (fire right-shoulder))" "(ready? right-shoulder)" "me")
     (("vent") "(vent)"
      "Throw off 40 heat at once. A flush cooler can do it every 10 seconds."
      "(when (> (heat) 85) (vent))")
     (("cooler") "cooler"
      "The part behind vent. Ask whether it is ready."
      "(when (and (> (heat) 60) (ready? cooler)) (vent))" "(ready? cooler)" "me")
     (("advance") "(advance)" "Walk at your rival." "(when (> (distance rival) 20) (advance))")
     (("retreat") "(retreat)" "Back away from your rival." "(when (< (distance rival) 10) (retreat))")
     (("circle") "(circle left)  (circle right)"
      "Run around your rival. If one side is going badly, try the other." "(circle right)")
     (("dodge") "(dodge left)  (dodge right)" "Burst sideways past your rival's aim." "(when (> (off-aim) 40) (dodge right))")
     (("jump") "(jump)" "Up to 5 metres high for just over a second. You cannot steer much in the air." "(when (< (distance missile) 12) (jump))")
     (("off-aim") "(off-aim)" "Degrees from your nose to your rival, whichever side it is on." "(when (< (off-aim) 25) (fire right-arm))" "(off-aim)" "rival")
     (("nearest") "(nearest things)" "The one closest to you." "(when missiles (turn (nearest missiles)))" "(nearest pillars)" "(nearest pillars)")
     (("behind?") "(behind? a b)" "True if a is at b's back." "(when (behind? rival me) (dodge left))" "(behind? me rival)" "rival")
     (("beyond") "(beyond a b metres)" "The spot past a, as b sees it. Past a pillar, that is where b cannot see you."
      "(move (beyond pillar rival 4))" "(distance (beyond pillar rival 4))" "(beyond pillar rival 4)")
     (("mod") "(mod a b)" "What is left of a after taking out b as often as it fits. With clock it makes things take turns."
      "(circle (if (< (mod (clock) 60) 30) left right))" "(mod 17 5)")
     (("spot") "(spot thing angle metres)"
      "A place measured from a thing and the way it faces, at the same height. Angles go clockwise: right is 90. You can move, turn or fire at it like any other thing."
      "(move (spot rival back 8))" "(distance (spot rival back 8))" "(spot rival back 8)")
     (("part") "(part thing place)"
      "A place on a mech, as a thing. Fire at it to hit that place, or ask how much armor it has left. It is nothing once it is shot off."
      "(fire right-arm (part rival right-arm))" "(armor (part rival legs))" "(part rival legs)")
     (("least" "most") "(least measure things)"
      "The thing for which a function gives the smallest number, or the largest."
      "(move (most (lambda (p) (distance p rival)) pillars))" "(least distance pillars)" "(least distance pillars)")
     (("find" "keep") "(find test things)  (keep test things)"
      "find gives the first thing that passes a test. keep gives all of them."
      "(when (find (lambda (m) (< (distance m) 9)) missiles) (jump))" "(count (keep clear? pillars))")
     (("count") "(count things)" "How many there are." "(when (= (count missiles) 0) (advance))" "(count missiles)")
     (("define") "(define (name inputs) ...)  (define name value)"
      "Add a word of your own, at the top of the program. A function costs nothing until you use it. You can redefine words like circle."
      "(define (cool?) (< (heat) 70)) (when (cool?) (fire right-arm))")
     (("let" "let*") "(let ((name value) ...) ...)"
      "Name values for the forms inside. With let*, a value can use the names before it."
      "(let ((gap (distance rival))) (when (< 8 gap 15) (fire right-arm)))")
     (("lambda") "(lambda (inputs) ...)"
      "A function without a name, to hand to least, most, find or keep, or to your own functions."
      "(move (least (lambda (p) (distance p rival)) pillars))")
     (("second") "(second form ...)"
      "What the second computer runs. It has few steps, but runs 30 times a second whatever the first one does, and fills in the orders the first left open."
      "(second (when (ready? right-arm) (fire right-arm)))")
     (("on") "(on hit form ...)  (on launch ...)  (on loss ...)"
      "A reflex. It runs once, the moment you are hit, your rival launches, or you lose a limb. Its orders come before all others for that tick."
      "(on launch (dodge left))")
     (("state") "(state name value)"
      "A value kept from thought to thought. It starts as given and changes only with set. A computer has room for only so many."
      "(state side left) (circle side)")
     (("set") "(set name value)"
      "Change something made with state. You can keep numbers, things, even functions. A kept thing stays where it was."
      "(state seen nil) (when (clear? rival) (set seen rival))")
     (("clock") "(clock)"
      "Ticks since the fight began, 30 to a second."
      "(circle (if (< (clock) 300) left right))" "(clock)" "me")
     (("roll") "(roll sides)"
      "A die: a whole number from 1 up to sides, new every time. Nobody can predict you if you cannot."
      "(when (= (roll 40) 1) (dodge (if (= (roll 2) 1) left right)))")
     (("macro") "(macro (name inputs) form)"
      "A form of your own. The inputs are put into it as they are written, not worked out first, so they can be orders."
      "(macro (safely order) (when (< (heat) 70) order)) (safely (fire right-arm))")
     (("when" "unless") "(when test order ...)  (unless test order ...)"
      "Give the orders only if the test is true. unless gives them only if it is false."
      "(when (< (heat) 70) (fire right-arm))")
     (("if") "(if test this that)"
      "Do this when the test is true, otherwise that."
      "(if (> (distance rival) 15) (advance) (retreat))")
     (("cond" "else") "(cond (test order ...) (else order ...))"
      "Try each test from the top and stop at the first that is true. else is always true."
      "(cond ((> (distance rival) 20) (advance)) (else (circle left)))")
     (("do") "(do order order ...)"
      "Several orders where only one fits. If two orders use the same part, the later one wins."
      "(if (< (heat) 60) (do (fire right-arm) (fire left-shoulder)) (retreat))")
     (("and" "or" "not") "(and a b)  (or a b)  (not a)"
      "Combine tests. and needs all of them, or needs any of them, not turns one around."
      "(when (and (< (heat) 70) (not missile)) (fire right-arm))")
     (("<" ">" "<=" ">=" "=") "(< a b)"
      "Compare numbers. The sign comes first: (< (heat) 70) means your heat is less than 70. Three or more must be in order."
      "(when (< 10 (distance rival) 20) (fire right-arm))")
     (("+" "-" "*" "/") "(+ a b)"
      "Whole numbers only. Dividing drops the remainder."
      "(when (< (+ (heat) 20) (heat rival)) (fire right-arm))")
     (("abs" "min" "max") "(abs a)  (min a b)  (max a b)"
      "A number without its sign, the smallest, and the largest."
      "(when (< (abs (bearing rival)) 25) (fire right-arm))" "(abs (bearing rival))" "rival")
     (("t" "nil") "t  nil"
      "True and nothing. nil counts as false, and so does asking about something that is not there."
      "(if missile (jump) nil)"))))
(defparameter +shelves+
  '(("things" "me" "rival" "wall" "pillar" "pillars")
    ("" "missile" "missiles" "mine" "mines")
    ("radar" "distance" "bearing" "height" "speed" "course" "clear?") ("core" "heat" "armor" "energy" "ready?" "seen?" "vent" "cooler")
    ("" "legs" "body")
    ("legs" "move" "turn" "ahead" "left" "right" "back") ("boosters" "boost" "up" "boosters")
    ("weapons" "fire" "left-arm" "right-arm")
    ("" "left-shoulder" "right-shoulder")
    ("library" "advance" "retreat" "circle" "dodge" "jump")
    ("" "off-aim" "nearest" "behind?" "beyond" "mod")
    ("computer" "define" "let" "let*" "lambda" "macro" "if" "when" "unless")
    ("" "cond" "else" "do" "and" "or" "not" "t" "nil")
    ("" "spot" "part")
    ("" "least" "most" "find" "keep" "count" "abs" "min" "max")
    ("" "second" "on")
    ("" "state" "set" "clock" "roll" "<" ">" "<=" ">=" "=" "+" "-" "*" "/"))
  "How the words are laid out: a part and what it gives you.")

(setf l:*usage*
      (lambda (word)
        (let ((e (lookup word)))
          (when e
            (flet ((names-it (text) (and text (search (format nil "(~a " word) text) (not (search "  " text)) text)))
              (or (names-it (entry-probe e)) (names-it (entry-example e))
                  ;; An entry for several words shows the first. The others are written the same way.
                  (let* ((u (entry-usage e)) (from (search (format nil "(~a " word) u)) (u (subseq u (or from 0) (search "  " u :start2 (or from 0)))) (gap (position #\Space u)))
                    (and gap (char= #\( (char u 0)) (format nil "(~a~a" word (subseq u gap))))))))))
(defun lookup (word) (find-if (lambda (e) (member word (entry-words e) :test #'string-equal)) +entries+))

(defun plain-p (c) (not (find c '(#\Space #\Newline #\Tab #\( #\) #\;))))
(defun word-at (text caret)
  "The word touching CARET, and where it starts."
  (let* ((from (or (let ((p (position-if-not #'plain-p text :end caret :from-end t))) (and p (1+ p))) 0))
         (to (or (position-if-not #'plain-p text :start caret) (length text))))
    (when (and (< from to) (not (find #\; text :start (x:line-start text caret) :end from)))
      (values (subseq text from to) from))))
(defun own-names (text)
  "Words the player has defined."
  (loop with at = 0
        for found = (search "(define " text :start2 at :test #'char-equal)
        while found
        do (setf at (+ found 8))
        when (let ((start (position-if #'plain-p text :start at))) (and start (word-at text start))) collect it))
(defun completions (text caret &optional (missing (constantly nil)))
  "Words that could finish the one being typed, and where it starts. Leaves out what the mech is MISSING."
  (multiple-value-bind (word from) (word-at text caret)
    (when (and word (= caret (+ from (length word))))
      (let ((found (remove-duplicates
                    (remove-if-not (lambda (w) (and (> (length w) (length word)) (string-equal word (subseq w 0 (length word)))))
                                   (append (own-names text) (remove-if (lambda (w) (some missing (l:needs w))) (loop for (nil . words) in +shelves+ append words))))
                    :test #'string-equal :from-end t)))
        (and found (values found from))))))
