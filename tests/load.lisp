(require :asdf)
(asdf:load-asd (truename "defmech.asd"))
(handler-bind ((warning (lambda (w) (unless (typep w 'style-warning) (format t "~&WARNING ~a~%" w)))))
  (asdf:load-system "defmech/session") (asdf:load-system "defmech/look"))
