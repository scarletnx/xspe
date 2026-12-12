;; runs the entry of low.lisp under ctil --eval (the lowered program calls it as main)
(in-package :sys.gc)
#+ctil (main)
