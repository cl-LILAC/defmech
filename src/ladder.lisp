;;;; The rivals. Beating two of a group opens the next. A beaten rival hands over
;;;; its program and some of its parts.
(defpackage :defmech.ladder
  (:use :cl) (:local-nicknames (:p :defmech.parts) (:sp :defmech.space))
  (:export :rival :rival-id :rival-name :rival-pilot :rival-group :rival-arena :rival-mood :rival-build :rival-prizes :rival-says :rival-yields
           :+rivals+ :+groups+ :find-rival :open-p :owned :reachable))
(in-package :defmech.ladder)

(defstruct rival id name pilot group arena mood build prizes says yields)
(defun build-from (ids)
  (let ((build p:+basic+))
    (dolist (id ids build) (setf build (if (eq :chip (p:part-slot (p:find-part id))) (p:fit-chip build id) (p:fit build id))))))
(defparameter +groups+ '("The yard" "The works" "The towers" "The cellar"))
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
     ("furnace" "Ruk" 1 "gate" :ember ("slab" "fins" "scatter" "brass") ("slab" "fins" "flush")
      "You will melt before I do."
      "Hm. Warm in here.")
     ("parallax" "Odile" 2 "spine" :noon ("rail" "brass" "memory" "survey") ("rail" "memory")
      "I do not aim at you. I aim at where you will be."
      "You were not where you were going to be.")
     ("hive" "Juniper" 2 "yard" :dawn ("swarm" "glass" "sorter" "hound" "skater") ("swarm" "glass" "foil")
      "One is a gift. Four is a conversation."
      "You counted. Nobody counts.")
     ("anvil" "Marl" 2 "flat" :storm ("treads" "turtle" "missile" "fins" "brass" "macro") ("treads" "turtle" "macro")
      "Walk around me. Go on. See if there is a soft side."
      "There was no soft side. You just kept hitting.")
     ("magpie" "Pim" 3 "grove" :dusk ("mines" "brass" "dice" "memory" "skater" "auto" "flicker") ("mines" "dice")
      "Mind your step! No, not that one."
      "Now who is going to pick all these up?")
     ("echo" "Ash" 3 "ring" :night ("oracle" "glass" "memory" "sorter" "survey" "missile" "flush" "skater") ("oracle")
      "Do that again. I was not ready. Now I am."
      "I remember every one of them. I will remember this one too.")
     ("eval" "nobody" 3 "spine" :void ("obsidian" "macro" "memory" "sorter" "survey" "dice" "oracle" "flush" "rail" "swarm" "treads") ("obsidian")
      "NO PILOT FOUND. EVALUATING."
      "=> NIL"))))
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
