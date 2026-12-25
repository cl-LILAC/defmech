(asdf:defsystem "defmech"
  :description "Program a mech in Lisp, then watch it fight"
  :depends-on ("defmech/session"))

(asdf:defsystem "defmech/core"
  :description "The pilot language and the deterministic simulation"
  :serial t
  :components ((:file "src/space") (:file "src/parts") (:file "src/library") (:file "src/lang") (:file "src/sim") (:file "src/ladder")))

(asdf:defsystem "defmech/look"
  :description "The 3D picture of a fight, in plain Lisp"
  :depends-on ("defmech/core")
  :serial t
  :components ((:file "src/raster") (:file "src/look") (:file "src/sound")))

(asdf:defsystem "defmech/session"
  :description "Matches, replays, editing and saves"
  :depends-on ("defmech/core")
  :serial t
  :components ((:file "src/text") (:file "src/manual") (:file "src/session")))

(asdf:defsystem "defmech/generix"
  :description "The desktop client"
  :depends-on ("defmech/session" "defmech/look" "generix/base")
  :serial t
  :components ((:file "client/window") (:file "client/rooms") (:file "client/speaker")))
