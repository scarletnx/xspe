;;;; screenshape.lisp - a machine's video mode reaches the platform's screen as the picture's shape (src/present/winmode.lisp,
;;;; vdhosts.lisp's HOST-SCR-SHAPE), before the screen is open as after it, on the presenters that show pictures there.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *shapes* nil)
(setf (symbol-function 'host-scr-shape)
      (lambda (aspect-w aspect-h)
        (push (list aspect-w aspect-h) *shapes*)
        nil))

(defun screen-shape-check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun screen-shape-main ()
  (setf (pr-open *present*) 0)
  (present-video-mode 512 240 4 3)
  (screen-shape-check "a mode set before the screen opens" *shapes* '((4 3)))
  (setf (pr-open *present*) 1)
  (present-video-mode 256 240 (* 16 2950000) (* 15 2128137))
  (screen-shape-check "an exact one, by two clocks" (first *shapes*) '(47200000 31922055))
  (setf (pr-open *present*) 0)
  nil)

(screen-shape-main)
