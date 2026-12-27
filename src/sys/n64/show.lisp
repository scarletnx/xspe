;;;; show.lisp - the N64 through the presenter: the VI's picture shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only (XSPE_MACHINE_MAIN), after the presenter. The
;;;; picture the VI scans out (present.lisp) becomes a picture of its size
;;;; (src/present/picture.lisp), blitted to the window or, offscreen, to the
;;;; image the device layer reads back and, with --dump-frames, writes as
;;;; a PPM. A VI that shows nothing (blank, or not set up) shows black.

(in-package :sys.n64)

;; src/lib/picture.lisp: the presenter's picture from the pixels, or black.
;; When the DEFINSN-derived core:grv RDP card renderer (rdpcard.lisp) is in the build, try direct GPU
;; VI scanout (RC-PRESENT-VI) first so frames whose VI_ORIGIN matches the active colour image avoid
;; RDRAM readback and CPU->GPU re-upload.
(defmacro define-n64-show ()
  (let ((rc-pkg (find-package :sys.n64.rdpcard)))
    (if (and rc-pkg (find-symbol "RC-PRESENT-VI" rc-pkg) (fboundp (find-symbol "RC-PRESENT-VI" rc-pkg)))
        (let ((rc-pres (find-symbol "RC-PRESENT-VI" rc-pkg))
              (rc-flush (find-symbol "RC-FLUSH-ALL" rc-pkg)))
          `(progn
             (define-picture-show n64-show-pixels (vi-picture-size) (x y) (vi-pixel x y))
             (defun n64-rdpgrv-flush ()
               (when (= (isa.rdp::rdp-pair *rdp*) 1)
                 (,rc-flush *rdp*))
               nil)
             (defun n64-show ()
               (when (= (isa.rdp::rdp-pair *rdp*) 1)
                 (let* ((s (vi-picture-size)) (w (logand s #xFFFF)) (h (ash s -16)))
                   (declare (type u32 w h))
                   (when (> w 0)
                     (let ((origin (logand (devreg vi origin) #xFFFFFF))
                           (stride (logand (devreg vi width) #xFFF))
                           (vtype (logand (devreg vi ctrl) 3)))
                       (declare (type u32 origin stride vtype))
                       (when (= (,rc-pres *rdp* origin stride w h vtype) 1)
                         (return-from n64-show nil))))))
               (n64-show-pixels)
               nil)))
        `(define-picture-show n64-show (vi-picture-size) (x y) (vi-pixel x y)))))
(define-n64-show)
