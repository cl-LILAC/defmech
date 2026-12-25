;;;; Parts. A build is one part for each slot and some chips. Together they decide
;;;; what the mech can do and which words its program may use.
(defpackage :defmech.parts
  (:use :cl)
  (:export :fact :part :part-id :part-slot :part-name :part-weight :part-text :part-words :part-facts :find-part :parts-for
           :+parts+ :+slots+ :+mounts+ :slot-kind :mount-name :+basic+ :build-part :build-chips :fit :fit-chip :weight-of :load-of :problem-with
           :spec :make-spec :spec-of :spec-armor :spec-speed :spec-even-p :spec-turn :spec-jump :spec-glide
           :spec-dash :spec-dash-heat :spec-dash-rest :spec-cooling :spec-vent :spec-rear :spec-steps :spec-mounts :spec-mount :spec-limbs :spec-guards :spec-every :spec-memory :spec-second :spec-reflex :spec-range :spec-arc :spec-clear :spec-noise :spec-sharp :spec-hidden :spec-jams :spec-energy :spec-charge :spec-dash-energy :spec-vent-energy :weapon-energy :weapon-drain :spec-build :+places+
           :weapon :make-weapon :weapon-kind :weapon-speed :weapon-life :weapon-rest :weapon-heat :weapon-damage
           :weapon-count :weapon-spread :weapon-turn
           :givers :missing :sockets))
(in-package :defmech.parts)

(defstruct weapon
  (kind :shell :type symbol) (speed 2700 :type fixnum) (life 45 :type fixnum) (rest 10 :type fixnum) (heat 75 :type fixnum)
  (damage 3 :type fixnum) (count 1 :type fixnum) (spread 0 :type fixnum) ; how far COUNT shots fan out
  (turn 0 :type fixnum)                                                  ; how sharply it can steer
  (energy 0 :type fixnum) (drain 0 :type fixnum)                         ; what a shot takes from you, and from whoever it hits
  (pool 0 :type fixnum))
;; The plain values are the first mech the game ever had. Tests use them.
(defstruct spec
  (armor 100 :type fixnum) (speed 100 :type fixnum) ; percent
  even-p                                            ; as fast backwards as forwards
  (turn 18 :type fixnum) (jump 520 :type fixnum) (glide 8 :type fixnum)
  (dash 10 :type fixnum) (dash-heat 90 :type fixnum) (dash-rest 45 :type fixnum)
  (cooling 5 :type fixnum) vent (rear 2 :type fixnum) (steps 256 :type fixnum)
  ;; What hangs on the left arm, the right arm, the left shoulder and the right shoulder.
  (mounts (vector nil (make-weapon) (make-weapon :kind :missile :speed 1050 :life 130 :rest 120 :heat 180 :damage 12 :turn 26) nil) :type simple-vector)
  ;; Armor of the left arm, right arm, left shoulder, right shoulder and legs. The body's is ARMOR.
  (limbs (vector 30 30 30 30 50) :type simple-vector)
  ;; Energy, in hundredths: how much the mech holds, what comes back each tick, and what a burst and a vent take.
  (energy 10000 :type fixnum) (charge 46 :type fixnum) (dash-energy 0 :type fixnum) (vent-energy 0 :type fixnum)
  ;; What the radar sees: how far, how wide each side of the nose, and beyond CLEAR how wrong (in hundredths of the distance).
  (range 70000 :type fixnum) (arc 1024 :type fixnum) (clear 20000 :type fixnum) (noise 5 :type fixnum) sharp
  (hidden 100 :type fixnum) (jams (vector 0 0) :type simple-vector) ; how much of a rival's radar range reaches this mech, and what it adds to their noise
  ;; The computer: it thinks every so many ticks and keeps so many values. A second one and reflexes have steps of their own.
  (every 1 :type fixnum) (memory 1 :type fixnum) (second 0 :type fixnum) (reflex 0 :type fixnum)
  (guards (vector nil nil) :type simple-vector) ; true for an arm that holds a shield
  build)
(defun spec-mount (spec i) (svref (spec-mounts spec) i))

(defstruct part id slot name (weight 0) text words facts)
(defparameter +slots+ '(:legs :plate :left-arm :right-arm :left-shoulder :right-shoulder :boosters :radar :cooler :generator :computer :second))
(defparameter +mounts+ '(:left-arm :right-arm :left-shoulder :right-shoulder) "The places that carry weapons, in the order a spec keeps them.")
(defparameter +places+ '(:left-arm :right-arm :left-shoulder :right-shoulder :legs :body) "Where a hit can land. The first four are the mounts.")
(defun slot-kind (slot) "What sort of part SLOT takes." (case slot ((:left-arm :right-arm) :arm) ((:left-shoulder :right-shoulder) :shoulder) (t slot)))
(defun mount-name (slot) "SLOT as a program writes it." (string-downcase slot))
(defparameter +power+
  '(("rail" :energy 30) ("lance" :energy 8) ("missile" :energy 6) ("swarm" :energy 10) ("mines" :energy 2) ("mortar" :energy 6)
    ("burst" :energy 10) ("flicker" :energy 6) ("comet" :energy 18) ("flush" :energy 15 :draw 1)
    ("hound" :draw 1) ("bat" :draw 1) ("oracle" :draw 3) ("brass" :draw 1) ("glass" :draw 2) ("obsidian" :draw 3))
  "What a part takes from the generator. ENERGY is for each use: a shot, a burst, a vent. DRAW is every second, used or not.
Guns that only throw metal take nothing.")
(defparameter +parts+
  (mapcar
   (lambda (e) (destructuring-bind (slot id name weight text words &rest facts) e
                 (make-part :slot slot :id id :name name :weight weight :text text :words words :facts (append facts (rest (assoc id +power+ :test #'string=))))))
   '((:legs "walker" "Walker legs" 0 "Two honest legs. No surprises." ()
      :load 100)
     (:legs "skater" "Skater legs" 0 "Quick on their feet and quick to turn, but they carry less." ()
      :load 84 :speed 112 :turn 22)
     (:legs "springer" "Springer legs" 0 "They jump half as high again, and can steer in the air." ()
      :load 92 :speed 98 :jump 660 :glide 40)
     (:legs "treads" "Treads" 0 "They carry almost anything, and go backwards as fast as forwards. They hardly leave the ground." ()
      :load 135 :speed 88 :turn 15 :jump 300 :even-p t)
     (:plate "foil" "Foil plate" 8 "Thin and light." () :armor 75)
     (:plate "steel" "Steel plate" 18 "The usual." () :armor 100)
     (:plate "slab" "Slab plate" 42 "Forty points more, and you will feel every one of them in the legs." () :armor 140)
     (:plate "turtle" "Turtle plate" 32 "Twenty points more, and the back is as thick as the front, so hits from behind count once." () :armor 120 :rear 1)
     (:plate "shade" "Shade plate" 10 "80 armor, and radars only see you from 4 tenths as far." () :armor 80 :hidden 40)
     (:plate "cage" "Cage plate" 22 "90 armor on the body, and arms, shoulders and legs that take twice as much as under any other plate." () :armor 90 :limbs 200)
     (:arm "hand" "Empty hand" 0 "Nothing in this hand. Nothing to carry, either." ())
     (:arm "auto" "Autocannon" 10 "Three shells a second. Each takes 3 armor." () :damage 3)
     (:arm "carbine" "Carbine" 6 "Four light shells a second of 2 armor each. Cool and easy to carry, and made for the other hand." ()
      :speed 2500 :life 30 :rest 8 :heat 36 :damage 2)
     (:arm "scatter" "Scatter cannon" 13 "Six pellets of 2 armor at once. They fan out, and die after 20 metres." ()
      :speed 2400 :life 8 :rest 26 :heat 165 :damage 2 :count 6 :spread 230)
     (:arm "rail" "Rail cannon" 25 "One shell every 2.5 seconds. It takes 13 armor and flies twice as fast." ()
      :speed 5400 :life 26 :rest 75 :heat 300 :damage 13)
     (:arm "lance" "Lance" 9 "A spike on a piston. It only reaches 6 metres, and takes 20 armor when it does." ()
      :kind :stab :speed 2000 :life 3 :rest 40 :heat 110 :damage 20)
     (:arm "buckler" "Buckler" 12 "A shield with 60 armor. Shots from the front on its side land on it and not on you." () :guard 60)
     (:arm "laser" "Laser" 11 "A beam of 3 armor, three times a second, that arrives at once. Each takes 10 energy and hardly any heat." ()
      :speed 16000 :life 4 :rest 10 :heat 20 :damage 3 :energy 10)
     (:arm "arc" "Arc thrower" 8 "Lightning for 16 metres. It takes 3 armor and 12 energy from what it hits." ()
      :speed 2700 :life 6 :rest 14 :heat 50 :damage 3 :energy 4 :drain 12)
     (:shoulder "none" "Empty shoulder" 0 "Nothing on this shoulder. Nothing to carry, either." ())
     (:shoulder "missile" "Missile rack" 10 "One missile every 4 seconds. It follows your rival and takes 12 armor." ()
      :kind :missile :speed 1050 :life 130 :rest 120 :heat 180 :damage 12 :turn 26)
     (:shoulder "swarm" "Swarm rack" 15 "Four small missiles every 6 seconds. They turn sharply and take 4 armor each." ()
      :kind :missile :speed 950 :life 110 :rest 180 :heat 230 :damage 4 :count 4 :spread 420 :turn 42)
     (:shoulder "mines" "Mine rack" 9 "Drops a mine where you stand, one every 3 seconds. It takes 15 armor from whoever walks on it." ()
      :kind :mine :speed 0 :life 900 :rest 90 :heat 60 :damage 15)
     (:shoulder "decoy" "Decoy" 5 "Drops a beacon that burns for 5 seconds. Missiles and plain radars take it for you while it is the nearer one." ()
      :kind :decoy :speed 0 :life 150 :rest 240 :heat 30 :damage 0 :energy 8)
     (:shoulder "jammer" "Jammer" 7 "No weapon. Your rival's radar reads you less exactly, from closer in. It takes 3 energy a second." () :jam 9 :draw 3)
     (:shoulder "tank" "Spare tank" 6 "No weapon: 80 more energy to hold." () :pool 80)
     (:shoulder "mortar" "Mortar" 14 "Lobs a bomb any way, over pillars. It lands 1.5 seconds later and takes 14 armor within 4 metres." ()
      :kind :bomb :speed 700 :life 45 :rest 90 :heat 150 :damage 14 :spread 4000)
     (:boosters "burst" "Burst boosters" 6 "A burst every 1.5 seconds. Each heats you by 16." ("boost" "up" "boosters") :dash-heat 165)
     (:boosters "flicker" "Flicker boosters" 8 "Short bursts, twice as often and with less heat." ("boost" "up" "boosters")
      :dash 6 :dash-heat 100 :dash-rest 24)
     (:boosters "comet" "Comet boosters" 13 "One burst that crosses half the arena. Hot, and slow to recover." ("boost" "up" "boosters")
      :dash 22 :dash-heat 270 :dash-rest 90)
     (:radar "eye" "Eye radar" 3 "Sees your rival and the wall: 70 metres ahead, and less exactly beyond 20." ()
      :range 70 :arc 90 :clear 20 :noise 5)
     (:radar "hound" "Hound radar" 5 "Also hears missiles and mines coming. A little further and wider than the eye." ("missile" "missiles" "mine" "mines")
      :range 80 :arc 120 :clear 24 :noise 4)
     (:radar "bat" "Bat radar" 5 "Also feels out the pillars, and knows when one is in the way. Exact and all round, but only for 60 metres." ("pillar" "pillars" "clear?")
      :range 60 :arc 180 :clear 60 :noise 0)
     (:radar "oracle" "Oracle radar" 12 "Sees everything, everywhere, and which way it is going. No decoy fools it." ("missile" "missiles" "mine" "mines" "pillar" "pillars" "clear?" "course")
      :range 130 :arc 180 :clear 40 :noise 2 :sharp t)
     (:radar "lens" "Lens radar" 6 "Exact at any distance, and never fooled, but only 30 degrees each side of the nose." ()
      :range 130 :arc 30 :clear 130 :noise 0 :sharp t :draw 2)
     (:cooler "fan" "Fan cooler" 5 "Cools by 15 a second." ())
     (:cooler "fins" "Fin cooler" 15 "Cools by 21 a second. Heavy, but it never needs asking." () :cooling 7)
     (:cooler "flush" "Flush cooler" 9 "Cools like a fan, and can throw off 40 heat at once every 10 seconds." ("vent" "cooler") :vent 400)
     (:generator "cell" "Cell generator" 0 "Holds 100 energy and makes 14 a second. Plenty for a plain mech." () :pool 100 :output 14)
     (:generator "dynamo" "Dynamo" 12 "Holds 100 energy and makes 24 a second." () :pool 100 :output 24)
     (:generator "bank" "Bank generator" 7 "Holds 250 energy and makes only 9 a second. A long first minute." () :pool 250 :output 9)
     (:generator "reactor" "Reactor" 24 "Holds 160 energy and makes 34 a second. You will carry little else." () :pool 160 :output 34)
     (:second "solo" "No second computer" 0 "One computer does all the thinking." ())
     (:second "page" "Page" 3 "A second computer of 24 steps that runs 30 times a second, whatever the first one is doing." ("second") :co 24 :draw 1)
     (:second "squire" "Squire" 6 "A second computer of 70 steps that runs 30 times a second." ("second") :co 70 :draw 2)
     (:computer "tin" "Tin computer" 8 "Thinks 10 times a second, 64 steps each time, one chip. A step is one word or number it looks at." ()
      :steps 64 :sockets 1 :every 3 :memory 2)
     (:computer "quartz" "Quartz computer" 9 "Thinks 30 times a second, but only 40 steps, with one chip. Quick and simple." () :steps 40 :sockets 1 :every 1 :memory 1)
     (:computer "brass" "Brass computer" 11 "Thinks 15 times a second, 140 steps, two chips." () :steps 140 :sockets 2 :every 2 :memory 4)
     (:computer "abacus" "Abacus computer" 9 "Thinks 6 times a second, but 500 steps, with four chips and a long memory." () :steps 500 :sockets 4 :every 5 :memory 16)
     (:computer "glass" "Glass computer" 15 "Thinks 30 times a second, 300 steps, three chips." () :steps 300 :sockets 3 :every 1 :memory 8)
     (:computer "obsidian" "Obsidian computer" 21 "Thinks 30 times a second, 700 steps, five chips." () :steps 700 :sockets 5 :every 1 :memory 16)
     (:chip "survey" "Survey chip" 1 "Names places, like 8 metres behind your rival. Move there, or fire at where it will be." ("spot"))
     (:chip "sorter" "Sorter chip" 1 "Picks one of several things, like the pillar furthest from your rival. You write the test." ("least" "most" "find" "keep" "count"))
     (:chip "memory" "Memory chip" 1 "Your program forgets everything 30 times a second. This lets it keep what you name." ("state" "set"))
     (:chip "dice" "Dice chip" 1 "A clock to do things in turn, and a die to be hard to predict." ("clock" "roll"))
     (:chip "scope" "Scope chip" 2 "Names the places on a mech, so you can aim at one or ask how much of it is left." ("part"))
     (:chip "reflex" "Reflex chip" 2 "Acts at once when you are hit, lose a limb or your rival launches, even between two thoughts." ("on"))
     (:chip "macro" "Macro chip" 1 "Lets you add forms of your own to the language, such as an order that waits until it can hit." ("macro")))))
(defun find-part (id) (or (find id +parts+ :key #'part-id :test #'string=) (error "No part called ~a" id)))
(defun parts-for (slot) "The parts that fit SLOT." (remove (slot-kind slot) +parts+ :key #'part-slot :test-not #'eq))
(defun fact (part key &optional default) (getf (part-facts part) key default))

;;; A build is a list of ids: one for each slot in order, then the chips.
(defparameter +basic+ '("walker" "steel" "hand" "auto" "none" "none" "burst" "eye" "fan" "cell" "tin" "solo"))
(defun same-id (a b) (string= a b))
(defun build-part (build slot) (find-part (nth (position slot +slots+) build)))
(defun build-chips (build) (nthcdr (length +slots+) build))
(defun sockets (build) (fact (build-part build :computer) :sockets 1))
(defun fit (build id &optional slot)
  "BUILD with the part ID in SLOT, or in the slot it belongs to. With no SLOT, something for an
arm goes to the right arm and something for a shoulder to the left one. A smaller computer
drops the chips it cannot hold."
  (let* ((part (find-part id)) (new (copy-list build))
         (slot (or slot (case (part-slot part) (:arm :right-arm) (:shoulder :left-shoulder) (t (part-slot part))))))
    (unless (eq (part-slot part) (slot-kind slot)) (error "~a does not go on the ~(~a~)." (part-name part) slot))
    ;; There is one of each part. Fitting it in a second place moves it, and what was here goes there.
    (let ((other (find-if (lambda (s) (and (not (eq s slot)) (eq (slot-kind s) (slot-kind slot)) (same-id id (nth (position s +slots+) build)))) +mounts+)))
      (when (and other (not (member id '("hand" "none") :test #'string=))) (setf (nth (position other +slots+) new) (nth (position slot +slots+) build))))
    (setf (nth (position slot +slots+) new) id)
    (subseq new 0 (min (length new) (+ (length +slots+) (sockets new))))))
(defun fit-chip (build id)
  "BUILD with the chip ID added, or taken out if it was there. Return BUILD itself if there is no room."
  (cond ((member id (build-chips build) :test #'same-id) (append (subseq build 0 (length +slots+)) (remove id (build-chips build) :test #'same-id)))
        ((< (length (build-chips build)) (sockets build)) (append build (list id)))
        (t build)))
(defun weight-of (build) (reduce #'+ build :key (lambda (id) (part-weight (find-part id)))))
(defun load-of (build) (fact (build-part build :legs) :load))
(defun problem-with (build)
  "Why BUILD cannot fight, or NIL."
  (let ((over (- (weight-of build) (load-of build))))
    (when (plusp over) (format nil "~d too heavy for ~a." over (string-downcase (part-name (build-part build :legs)))))))

(defun weapon-of (part)
  (when (fact part :damage) (apply #'make-weapon :allow-other-keys t (part-facts part))))
(defun spec-of (build)
  "What BUILD can do. Half a load walks at full speed, an empty mech faster and a full one slower."
  (flet ((get-fact (slot key default) (fact (build-part build slot) key default)))
    (make-spec :build build :armor (get-fact :plate :armor 100) :rear (get-fact :plate :rear 2)
               :speed (floor (* (get-fact :legs :speed 100) (- 130 (floor (* 60 (weight-of build)) (load-of build)))) 100)
               :even-p (get-fact :legs :even-p nil) :turn (get-fact :legs :turn 18) :jump (get-fact :legs :jump 520) :glide (get-fact :legs :glide 8)
               :dash (get-fact :boosters :dash 10) :dash-heat (get-fact :boosters :dash-heat 90) :dash-rest (get-fact :boosters :dash-rest 45)
               :cooling (get-fact :cooler :cooling 5) :vent (get-fact :cooler :vent nil) :steps (get-fact :computer :steps 64)
               :mounts (map 'simple-vector (lambda (slot) (weapon-of (build-part build slot))) +mounts+)
               :limbs (let* ((share (get-fact :plate :limbs 100)) (limb (floor (* 40 share) 100))) ; the same under every plate but the cage
                        (vector (+ limb (get-fact :left-arm :guard 0)) (+ limb (get-fact :right-arm :guard 0)) limb limb (floor (* 60 share) 100)))
               ;; A second is 30 ticks, and energy is kept in hundredths. Whatever is fitted, a little always comes back.
               :energy (* 100 (+ (get-fact :generator :pool 100) (get-fact :left-shoulder :pool 0) (get-fact :right-shoulder :pool 0)))
               :charge (max 7 (floor (* 100 (- (get-fact :generator :output 14) (loop for slot in +slots+ sum (get-fact slot :draw 0)))) 30))
               :dash-energy (* 100 (get-fact :boosters :energy 0)) :vent-energy (* 100 (get-fact :cooler :energy 0))
               :range (* 1000 (get-fact :radar :range 70)) :arc (floor (* 4096 (get-fact :radar :arc 90)) 360)
               :clear (* 1000 (get-fact :radar :clear 20)) :noise (get-fact :radar :noise 5) :sharp (get-fact :radar :sharp nil)
               :hidden (get-fact :plate :hidden 100) :jams (vector (get-fact :left-shoulder :jam 0) (get-fact :right-shoulder :jam 0))
               :every (get-fact :computer :every 1) :memory (get-fact :computer :memory 2) :second (get-fact :second :co 0)
               :reflex (if (member "reflex" build :test #'same-id) 30 0)
               :guards (vector (and (get-fact :left-arm :guard nil) t) (and (get-fact :right-arm :guard nil) t)))))

;;; Words
(defun givers (word)
  "The parts that provide WORD. NIL means every mech knows it."
  (remove-if-not (lambda (p) (member word (part-words p) :test #'string-equal)) +parts+))
(defun missing (word build)
  "What to say if BUILD has no part for WORD, or NIL if it can be used."
  (let ((givers (givers word)) (mount (and (> (length word) 5) (string-equal "fire " (subseq word 0 5)) (find (subseq word 5) +mounts+ :key #'mount-name :test #'string-equal))))
    (when (and (> (length word) 6) (string-equal "state " (subseq word 0 6)))
      (let ((count (parse-integer word :start 6)) (room (fact (build-part build :computer) :memory 2)))
        (return-from missing (and (> count room) (format nil "This program keeps ~d values with state, and the ~a has room for ~d." count (string-downcase (part-name (build-part build :computer))) room)))))
    (when (and mount (null (weapon-of (build-part build mount))))
      (return-from missing (format nil "the ~a is empty. Fit something there in the garage." (substitute #\Space #\- (mount-name mount)))))
    (unless (or (null givers) (some (lambda (p) (member (part-id p) build :test #'same-id)) givers))
      (format nil "~a needs ~:[the~;a~] ~a." (string-downcase word) (rest givers)
              (if (rest givers)
                  (format nil "~(~a~), like the ~a" (part-slot (first givers)) (string-downcase (part-name (first givers))))
                  (string-downcase (part-name (first givers))))))))
