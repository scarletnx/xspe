;;;; compose.lisp - the DS's E2D-COMPOSE and E2D-DRAW-OBJECTS: each engine's line and its objects by the rules of a pixel
;;;; (src/isa/nds2d/lines.lisp, objlines.lisp) over copies of its memories, which the writers' marks (vram.lisp) keep up.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The extended palettes change only with VRAMCNT (no writer reaches a bank while it is theirs), which marks the
;;;; spaces' pages, and that copies all again.

(in-package :sys.nds)

;; a copy for engine A and one for B, and the same two over bands.lisp's copy of the memories, of the backgrounds'
;; memories and of the objects': none is part of a save state, each is filled again from what it copies
(declaim (type (simple-array (unsigned-byte 64) (4)) *compose-marks* *compose-object-marks*))
(defvar *compose-marks* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *compose-object-marks* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *compose-a* (isa.nds2d:make-p2))
(defvar *compose-b* (isa.nds2d:make-p2))
(defvar *compose-bands-a* (isa.nds2d:make-p2))
(defvar *compose-bands-b* (isa.nds2d:make-p2))
(defvar *objects-a* (isa.nds2d:make-p2o))
(defvar *objects-b* (isa.nds2d:make-p2o))
(defvar *objects-bands-a* (isa.nds2d:make-p2o))
(defvar *objects-bands-b* (isa.nds2d:make-p2o))
(define-run-variables *compose-marks* *compose-object-marks* *compose-a* *compose-b* *compose-bands-a* *compose-bands-b*
                      *objects-a* *objects-b* *objects-bands-a* *objects-bands-b*)

(defun compose-take (bands)
  "the writers' marks since the last line of the live memories (BANDS 0) or of bands.lisp's copy, for both engines'
   backgrounds and objects"
  (declare (type u8 bands))
  (let ((new (if (= bands 1) *compose-copied* *compose-changed*)))
    (declare (type u64 new))
    (when (/= new 0)
      (dotimes (n 2)
        (let ((j (+ (* 2 bands) n)))
          (declare (type (integer 0 3) j))
          (setf (aref *compose-marks* j) (logior (aref *compose-marks* j) new)
                (aref *compose-object-marks* j) (logior (aref *compose-object-marks* j) new))))
      (if (= bands 1) (setq *compose-copied* 0) (setq *compose-changed* 0))))
  nil)

(defun compose-object-units (id marks)
  "what P2O-SYNC copies again for engine ID after the writes that MARKS names"
  (declare (type u8 id) (type u64 marks))
  (when (logbitp +changed-map+ marks) (return-from compose-object-units (- (ash 1 18) 1)))
  (let ((store (if (= *compose-bands* 1) +bands-store+ +vram-store+))
        (obj (space-first (if (= id 0) +vram-obja+ +vram-objb+)))
        (changed 0))
    (declare (type u32 store obj) (type u64 changed))
    (dotimes (i (if (= id 0) 16 8))        ; the objects' 16 KiB pages
      (let ((e (aref *vram-page* (+ obj i))))
        (declare (type u32 e))
        (when (and (/= e 0) (logbitp (ash (- e store) -14) marks))
          (setq changed (logior changed (wrap 64 (ash 1 i)))))))
    (when (logbitp +changed-pal+ marks)
      (setq changed (logior changed (ash 1 isa.nds2d:+p2o-unit-pal+))))
    changed))

(defun compose-units (id marks)
  "what P2-SYNC copies again for engine ID after the writes that MARKS names, through the spaces as they are mapped"
  (declare (type u8 id) (type u64 marks))
  (when (logbitp +changed-map+ marks) (return-from compose-units (- (ash 1 35) 1)))
  (let ((store (if (= *compose-bands* 1) +bands-store+ +vram-store+))
        (bg (space-first (if (= id 0) +vram-bga+ +vram-bgb+)))
        (changed 0))
    (declare (type u32 store bg) (type u64 changed))
    (dotimes (i (if (= id 0) 32 8))        ; the backgrounds' 16 KiB pages
      (let ((e (aref *vram-page* (+ bg i))))
        (declare (type u32 e))
        (when (and (/= e 0) (logbitp (ash (- e store) -14) marks))
          (setq changed (logior changed (wrap 64 (ash 1 i)))))))
    (when (logbitp +changed-pal+ marks)
      (setq changed (logior changed (ash 1 isa.nds2d:+p2-unit-pal+))))
    changed))

(defun isa.nds2d:e2d-compose (e line)
  "line LINE of engine E composed into E2D-SHOWN"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (let* ((id (isa.nds2d:e2d-id e)) (k (+ id (* 2 *compose-bands*))))
    (declare (type u32 id k))
    (compose-take *compose-bands*)
    (let ((p (case k (0 *compose-a*) (1 *compose-b*) (2 *compose-bands-a*) (t *compose-bands-b*)))
          (marks (aref *compose-marks* k)))
      (declare (type u64 marks))
      (when (/= marks 0)
        (isa.nds2d:p2-sync p e (compose-units id marks))
        (setf (aref *compose-marks* k) 0))
      (isa.nds2d:p2-compose p e line)))
  nil)

(defun isa.nds2d:e2d-draw-objects (e line)
  "the objects' line LINE of engine E into its o-col, o-prio, o-kind, o-alpha, o-win"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (let* ((id (isa.nds2d:e2d-id e)) (k (+ id (* 2 *compose-bands*))))
    (declare (type u32 id k))
    (compose-take *compose-bands*)
    (let ((p (case k (0 *objects-a*) (1 *objects-b*) (2 *objects-bands-a*) (t *objects-bands-b*)))
          (marks (aref *compose-object-marks* k)))
      (declare (type u64 marks))
      (when (/= marks 0)
        (isa.nds2d:p2o-sync p e (compose-object-units id marks))
        (setf (aref *compose-object-marks* k) 0))
      (isa.nds2d:p2o-line p e line)))
  nil)
