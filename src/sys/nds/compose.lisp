;;;; compose.lisp - the DS's E2D-COMPOSE: each engine's line by the rules of a pixel (src/isa/nds2d/lines.lisp) over a
;;;; copy of its memories, which the writers' marks (vram.lisp) keep up.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The extended palettes change only with VRAMCNT (no writer reaches a bank while it is theirs), which marks the
;;;; spaces' pages, and that copies all again.

(in-package :sys.nds)

;; a copy for engine A and one for B, and the same two over bands.lisp's copy of the memories: none is part of a
;; save state, each is filled again from what it copies
(declaim (type (simple-array (unsigned-byte 64) (4)) *compose-marks*))
(defvar *compose-marks* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *compose-a* (isa.nds2d:make-p2))
(defvar *compose-b* (isa.nds2d:make-p2))
(defvar *compose-bands-a* (isa.nds2d:make-p2))
(defvar *compose-bands-b* (isa.nds2d:make-p2))
(define-run-variables *compose-marks* *compose-a* *compose-b* *compose-bands-a* *compose-bands-b*)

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
  (let* ((id (isa.nds2d:e2d-id e)) (bands *compose-bands*) (k (+ id (* 2 bands)))
         (new (if (= bands 1) *compose-copied* *compose-changed*)))
    (declare (type u32 id k) (type u8 bands) (type u64 new))
    (when (/= new 0)
      (dotimes (n 2)
        (let ((j (+ (* 2 bands) n)))
          (declare (type (integer 0 3) j))
          (setf (aref *compose-marks* j) (logior (aref *compose-marks* j) new))))
      (if (= bands 1) (setq *compose-copied* 0) (setq *compose-changed* 0)))
    (let ((p (case k (0 *compose-a*) (1 *compose-b*) (2 *compose-bands-a*) (t *compose-bands-b*)))
          (marks (aref *compose-marks* k)))
      (declare (type u64 marks))
      (when (/= marks 0)
        (isa.nds2d:p2-sync p e (compose-units id marks))
        (setf (aref *compose-marks* k) 0))
      (isa.nds2d:p2-compose p e line)))
  nil)
