;;;; pcframe.lisp - the presenter on a PICA200: pictures to the platform's screen, shown, shot.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A build with XSPE_GPU=pica. The PICA is opened once (host.lisp's HOST-PICA-OPEN: a 3DS's
;;;; GPU through the GSP, or none, and then the reference PICA200 of src/isa/pica/raster.lisp
;;;; draws in the presenter's memory, pcraster.lisp). A machine's picture is given to the
;;;; platform's screen (vdhosts.lisp: a window, or offscreen for --shot and --dump-frames) by the
;;;; CPU. NOT DESCRIBED YET (a gap, named in the report): on a 3DS a picture would be copied into
;;;; a colour buffer and given to the screen by the display transfer (HOST-PICA-DISPLAY); here no
;;;; screen of the 3DS exists to check it on.

(in-package :present)

(defconstant +pc-screen-w+ 1024)
(defconstant +pc-screen-h+ 512)
(declaim (type u8 *pc-gpu*))
(defparameter *pc-gpu* 0)                  ; 1 a PICA through the platform, 0 the reference

(define-screen-frame pc
  :max-w 1024 :max-h 1024
  :shown-w 0 :shown-h 0
  :screen-w +pc-screen-w+ :screen-h +pc-screen-h+
  :clamp-w +pc-screen-w+ :clamp-h +pc-screen-h+
  :show-helper pc-screen-out
  :before-open ((setq *pc-gpu* (if (= (host-pica-open) 0) 1 0)))
  :after-open ((if (= *pc-gpu* 1)
                   (host-write-string "present: on the PICA200 (the GSP)")
                   (host-write-string "present: no PICA200: the reference PICA200 draws in memory"))
               (host-newline))
  :before-close ((host-write-string "present: PICA200: ") (host-write-udec *pc-frames*)
                 (host-write-string " frames shown") (host-newline)
                 (pc-raster-summary))
  :close-device ((when (= *pc-gpu* 1) (host-pica-close))))
