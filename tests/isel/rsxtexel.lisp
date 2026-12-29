;;;; rsxtexel.lisp - a fragment program's texture read under a key that says how the unit reads the fields (isel_rsxtexel).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TEX and its doubled form, to a whole register and to a half one, for every way the unit takes a field: the graph gives
;;;; for all 256 bytes what SHADE-TEXEL gives (tests/isa/rsx/texmod.lisp holds that against a console), and a program that
;;;; asks SEQ for the half of n / 255 finds byte n. Printed: the graph's nodes beyond those of a texel left alone.

(in-package :isel)

(defvar *tx-first* 0 "lane 0's byte")

(defun grvrun-sample (frame imm n mask)
  "lane L's four channels: the byte *TX-FIRST* + L as unorm"
  (declare (type (simple-array u32 (8192)) frame) (type u32 imm n mask) (ignorable imm n mask))
  (dotimes (l 8)
    (dotimes (c 4)
      (setf (aref frame (+ +gf-sres+ (* c 8) l)) (f32-bits (/ (float (logand (+ *tx-first* l) 255) 1.0) 255.0)))))
  nil)

(let ((k (make-rsx-shade-key)) (cslots (make-array 256 :element-type 'u32 :initial-element 0)) (addr #x24000) (bad 0)
      (alone (list 0 0))
      (frame (make-array 8192 :element-type 'u32 :initial-element 0))
      (banks (make-array 4096 :element-type 'u32 :initial-element 0)))
  (dotimes (u 16) (setf (aref (rsk-tex-kind k) u) 1))
  (labels ((put (&rest slots)
             (loop for w in (isa.rsx::fp-memory-words slots) for a from addr by 4 do (mem-write 32 a w)))
           (tex (half twice end)
             (isa.rsx::fp-assemble 'isa.rsx::tex :dst 0 :half half :bx2 twice :tex 0 :attr 4 :src0 (isa.rsx::fp-src-bits :input 0)
                                   :end end))
           (key (half read control clamped)
             (setf (rsk-shader-control k) (if half 0 #x40) (aref (rsk-tex-control k) 0) control
                   (aref (rsk-tex-texel k) 0) (logior read (ash read 3) (ash read 6) (ash read 9) (ash clamped 12))))
           (build (what)
             (when (= (rsxgrv-fp-stage-graph addr k *gs-iface* cslots) #xFFFFFFFF) (error "isel_rsxtexel: ~A is refused" what))
             (grv-dead))
           (run (what judge)
             (let ((wrong 0))
               (loop for first below 256 by 8
                     do (setq *tx-first* first)
                        (dotimes (i 8192) (setf (aref frame i) 0))
                        (setf (aref frame +gf-ctl+) 255 (aref frame (+ +gf-ctl+ 1)) 255)
                        (unless (= (grvrun frame banks) 0) (error "isel_rsxtexel: ~A did not run" what))
                        (dotimes (l 8)
                          (dotimes (c 4)
                            (unless (= (aref frame (+ +gf-out+ (* 8 c) l)) (funcall judge (+ first l) c)) (incf wrong)))))
               (incf bad wrong)
               wrong)))
    (dolist (half '(nil t))
      (put (tex half nil t))
      (key half 0 0 0)
      (setf (nth (if half 1 0) alone) (build "a texel left alone"))
      (loop for (name read how control clamped) in '(("a byte" 1 0 0 0) ("5 bits" 2 0 0 0) ("6 bits" 3 0 0 0)
                                                     ("decoded by the view" 4 0 0 0) ("a signed byte" 1 1 #xF0 0)
                                                     ("a signed byte held at -1" 1 2 #xF0 1) ("a biased byte" 1 3 #xF 0)
                                                     ("an sRGB byte" 1 4 #xF00 0))
            do (dolist (twice '(nil t))
                 (put (tex half twice t))
                 (key half read control clamped)
                 (let ((n (- (build name) (nth (if half 1 0) alone))))
                   (format t "~A~:[~;, doubled~], to a ~:[whole~;half~] register: ~D nodes more, ~D wrong~%" name twice half n
                           (run name (lambda (b c)
                                       (declare (ignore c))
                                       (shade-texel (f32-bits (/ (float b 1.0) 255.0)) read how (if twice 1 0)))))))))
    ;; the find that began this: a number kept in a byte, asked for by its half
    (put (tex nil nil nil)
         (isa.rsx::fp-assemble 'isa.rsx::seq :dst 0 :prec 1 :src0 (isa.rsx::fp-src-bits :temp 0)
                                             :src1 (isa.rsx::fp-src-bits :const 0) :p0 1 :p1 1 :end t)
         (isa.rsx::fp-constant (/ 3.0 255.0) (/ 1.0 255.0) (/ 200.0 255.0) (/ 255.0 255.0)))
    (key nil 1 0 0)
    (build "SEQ")
    ;; the stage graph packs its constants: place 0 of bank 1's part for them holds the slot CSLOTS names
    (dotimes (c 4)
      (setf (aref banks (+ +gf-bank+ (* 4 +rsx-fp-params+) c)) (isa.rsx:fp-fetch-word (+ addr (* 16 (aref cslots 0)) (* 4 c)))))
    (format t "SEQ against 3, 1, 200 and 255: ~D wrong~%"
            (run "SEQ" (lambda (b c) (if (= b (nth c '(3 1 200 255))) (f32-bits 1.0) 0)))))
  (when (> bad 0) (error "isel_rsxtexel: ~D wrong" bad)))
