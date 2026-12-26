;;;; dsrules.lisp - the DS's 3D picture by the graphics chip from its rules (src/sys/nds/gxcard.lisp), against the processor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On a host that runs without a card (loaded before this). Two engines have the same random rendering registers, texture and
;;;; palette memory and polygons (tests/isa/ndsgx/any.lisp): *CPU*'s pixels and passes are the processor's, *CARD*'s the draws'.
;;;; After the rear plane, after each polygon and after edges and fog, colour, depth and attributes of the whole picture have to
;;;; be the same. The same pictures once more with a fault planted in what the card gets have to differ. The test counts the
;;;; rules that the polygons which drew something had, and fails where one of them was never there.

(in-package :isa.ndsgx)

(declaim (type prim *cpu* *card*) (type u32 *plant* *wrong*))
(defvar *cpu* (make-prim))
(defvar *card* (make-prim))
(defparameter *plant* 0 "0, or the fault planted in what the card gets: 1 the palette's memory as the texture, 2 the texture 256
 halfwords off, 3 the picture read a row off, 4 a bit of each entry of the toon table turned")
(defparameter *wrong* 0)

(defvar *reached* nil "((rule or (rule setting)) . polygons that had it and drew something)")
(defparameter *wanted*
  (append (mapcar #'insn-name (isa-insn-list 'px)) (mapcar #'insn-name (isa-insn-list 'pass))
          '((texel-i2 0) (texel-i2 1) (texel-i4 0) (texel-i4 1) (texel-i8 0) (texel-i8 1) (put 0) (put 1) (put 2) (put 3))))

(defun reach (g kind-of list)
  (dotimes (k (pixel-steps g))
    (let* ((w (aref (pixel-program g) k)) (name (insn-name (nth (funcall kind-of w) (isa-insn-list list)))))
      (dolist (what (cons name (case name
                                 ((texel-i2 texel-i4 texel-i8) (list (list name (ldb (byte 1 29) w))))
                                 (put (list (list name (+ (ldb (byte 1 15) w) (* 2 (ldb (byte 1 11) w)))))))))
        (let ((e (assoc what *reached* :test #'equal))) (if e (incf (cdr e)) (push (cons what 1) *reached*)))))))

(defun planted ()
  "the card's memory with *PLANT* in it"
  (when (/= *plant* 0)
    (case *plant*
      (1 (let ((at (present:present-raster-upload-begin 1024 256)))
           (dotimes (i 262144) (present:present-raster-put32 (+ at (* 4 i)) (aref (pixel-palette *card*) (mod i 131072))))
           (present:present-raster-upload 0 512 1024 256 at)))
      (2 (let ((at (present:present-raster-upload-begin 1024 256)))
           (dotimes (i 262144) (present:present-raster-put32 (+ at (* 4 i)) (aref (pixel-texture *card*) (mod (+ i 256) 262144))))
           (present:present-raster-upload 0 512 1024 256 at))))))

(defun differ (what n)
  "how many pixels of the two pictures differ, the card's fetched into the check's arrays"
  (unless (and (= (gx-card-fetch 0 *gx-card-col*) 1) (= (gx-card-fetch 64 *gx-card-dep*) 1) (= (gx-card-fetch 128 *gx-card-att*) 1))
    (error "the card's memory was not read"))
  (let ((d 0) (off (if (= *plant* 3) 256 0)))
    (dotimes (i 49152)
      (let ((j (mod (+ i off) 49152)))
        (unless (and (= (aref *gx-card-col* j) (aref (gx-col *cpu*) i)) (= (aref *gx-card-dep* j) (aref (gx-dep *cpu*) i))
                     (= (aref *gx-card-att* j) (aref (gx-att *cpu*) i)))
          (incf d))))
    (when (and (> d 0) (= *plant* 0))
      (incf *wrong*)
      (when (< *wrong* 6) (format t "~A ~D, POLYGON_ATTR ~8,'0X TEXIMAGE_PARAM ~8,'0X: ~D pixels differ~%" what n
                                  (aref (gx-p-attr *cpu*) 0) (aref (gx-p-texp *cpu*) 0) d))
      ;; the card's memory made as the processor's, so that a fault is counted once
      (dolist (m (list (cons 0 (gx-col *cpu*)) (cons 64 (gx-dep *cpu*)) (cons 128 (gx-att *cpu*))))
        (let ((at (present:present-raster-upload-begin 1024 48)))
          (dotimes (i 49152) (present:present-raster-put32 (+ at (* 4 i)) (aref (cdr m) i)))
          (present:present-raster-upload 0 (car m) 1024 48 at))))
    d))

(defun both (seed f)
  "F of each engine from the same SEED on: the processor's first"
  (setq *any-seed* seed *gx-card-drawing* 0)
  (funcall f *cpu*)
  (setq *any-seed* seed *gx-card-drawing* 1)
  (funcall f *card*)
  (setq *gx-card-drawing* 0))

(defun stencil-count (g)
  "how many pixels have the shadow stencil bit set"
  (let ((n 0))
    (dotimes (i 49152) (when (/= (logand (aref (gx-att g) i) +att-stencil+) 0) (incf n)))
    n))

(defun shadow-quad (g mode id z)
  "a quad at (10,10)-(40,40) of MODE, ID and depth Z, so shadow-mask and shadow-draw always meet"
  (let ((xs '(10 40 40 10)) (ys '(10 10 40 40)))
    (setf (aref (gx-p-n g) 0) 4
          (aref (gx-p-attr g) 0) (logior (ash mode 4) (ash 31 16) (ash id 24))
          (aref (gx-p-texp g) 0) 0
          (aref (gx-p-flags g) 0) 0)
    (dotimes (j 4)
      (setf (aref (gx-p-v g) j) j
            (aref (gx-p-z g) j) z
            (aref (gx-p-w g) j) 1024
            (vx g fx j) (nth j xs) (vx g fy j) (nth j ys)
            (vx g fr j) 256 (vx g fg j) 256 (vx g fb j) 256))))

(defun draw (pictures polygons)
  "PICTURES of POLYGONS each both ways -> the pixels that differed, all checks added"
  (let ((all 0))
    (setq *any-seed* 20261224)
    (dotimes (i pictures)
      (let ((seed *any-seed*))
        ;; the clear image too (DISP3DCNT bit 14), which ANY-REGISTERS leaves out; picture 0 exercises fog-all and a shadow
        ;; volume, picture 1 fog-alone, so rare rules are always reached
        (both seed (lambda (g)
                     (any-registers g)
                     (let ((dc (logior (gx-render-disp-cnt g) (ash (any-below 2) 14))))
                       (when (= *plant* 0)
                         (cond ((= i 0)
                                (setq dc (logior (logand dc (lognot (logior #x40 #x4000))) #x80))
                                (setf (aref (gx-rraw g) #x10) 0 (aref (gx-rraw g) #x24) 255 (aref (gx-rraw g) #x25) 127))
                               ((= i 1)
                                (setq dc (logior dc #xC0)))))
                       (setf (gx-render-disp-cnt g) dc)))))
      (gx-card-memories *card*)
      (planted)
      (let ((seed *any-seed*))
        (both seed (lambda (g) (gx-pass g 0))))
      (reach *cpu* #'core::ndsgx-pass-nodes-kind 'pass)
      (incf all (differ "rear plane" i))
      (dotimes (k polygons)
        (let ((seed *any-seed*) (before (gx-pixels *cpu*)) (stencil (stencil-count *cpu*)))
          (both seed (lambda (g)
                       (any-polygon g)
                       (when (and (= *plant* 0) (= i 0) (< k 3))
                         (case k
                           (0 (shadow-quad g 0 5 #x4000))
                           (1 (shadow-quad g 3 0 #x8000))
                           (2 (shadow-quad g 3 7 #x2000))))
                       (when (and (= *plant* 4) (eq g *card*)) (dotimes (j 32) (setf (aref (pixel-toon g) j) (logxor (aref (pixel-toon g) j) #x421))))
                       (polygon-gfx g 0)))
          (when (or (> (gx-pixels *cpu*) before) (/= (stencil-count *cpu*) stencil))
            (reach *cpu* #'core::ndsgx-px-nodes-kind 'px))
          (incf all (differ "polygon" k))
          (when (= *plant* 4) (px-bind-toon *card*))))
      (let ((seed *any-seed*))
        (both seed (lambda (g) (gx-pass g 1))))
      (reach *cpu* #'core::ndsgx-pass-nodes-kind 'pass)
      (incf all (differ "edges and fog" i)))
    all))

(defun whole ()
  "GX-RENDER itself, the card's with --raster-check 1: one polygon in its list"
  (both (setq *any-seed* 77) #'any-registers)
  (dolist (g (list *cpu* *card*))
    (setf (gx-render-count g) 1 (aref (gx-rlist g) 0) 0 (gx-bound g) 0 (gx-draws g) 0))
  (both (setq *any-seed* 78) #'any-polygon)
  (setq *gx-card* 0) (gx-render *cpu*)
  (setq *gx-card* 1 *gx-card-check* 1) (gx-render *card*)
  (when (/= (gx-draws *card*) (gx-draws *cpu*))
    (error "gx-draws double-counted under --raster-check 1: card ~D cpu ~D" (gx-draws *card*) (gx-draws *cpu*)))
  (let ((d 0))
    (dotimes (i 49152) (unless (and (= (aref (gx-col *cpu*) i) (aref (gx-col *card*) i)) (= (aref *gx-card-col* i) (aref (gx-col *cpu*) i))) (incf d)))
    (setq *gx-card-check* 0)
    (gx-render *card*)
    (dotimes (i 49152) (unless (= (aref (gx-col *cpu*) i) (aref (gx-col *card*) i)) (incf d)))
    d))

(present:present-open 64 32 2)
(gx-reset *cpu*) (gx-init-gfx *cpu*) (gx-reset *card*) (gx-init-gfx *card*)
(dotimes (i 262144) (setf (aref *tex-mem* i) (any-below 65536)))
(dotimes (i 49152) (setf (aref *pal-mem* i) (any-below 65536)))
(unless (= (gx-card-open) 0) (error "no memory"))
(unless (present:pixel-raster-open) (error "2D pixel-raster-open failed after gx-card-open"))
(let ((d (draw *pictures* *polygons*)))
  (format t "~D pictures of ~D polygons: ~D checks with a difference, ~D pixels, the card's programs ~D and ~D~%" *pictures* *polygons* *wrong* d
          *ds-px-made* *ds-pass-made*)
  (when (or (> d 0) (= *gx-card-missed* 1)) (error "the two ways differ, or a part was not drawn")))
(let ((pipes-before present::*swg-npipes*))
  (unless (and (present:pixel-raster-open) (/= (present:pixel-picture-output 256 384) 0))
    (error "2D pixel-picture-output failed alongside 3D gx-card-open"))
  (when (/= present::*swg-npipes* pipes-before)
    (error "2D pixel-raster-open tore down 3D pipelines: ~D -> ~D" pipes-before present::*swg-npipes*)))
(let ((never (remove-if (lambda (w) (assoc w *reached* :test #'equal)) *wanted*)))
  (format t "~D rules and settings of them; never there: ~A~%" (length *wanted*) (or never "none"))
  (when never (error "the polygons reached not all of the rules")))
(let ((d (whole)))
  (format t "gx-render both ways: ~D pixels differ~%" d)
  (when (> d 0) (error "gx-render differs")))
(dolist (p '(1 2 3 4))
  (setq *plant* p *gx-card-bound* (wrap 32 (- *px-bound* 1)) *gx-card* 1)
  (let ((d (draw 1 12)))
    (format t "planted fault ~D: ~D pixels differ~%" p d)
    (when (= d 0) (error "a planted fault was not seen"))))
(present:present-close)
