;;;; isa.lisp - exhaustive decode, encode, field roundtrip, and listing tests for src/isa/ge.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ge)

(defparameter *fails* 0)

(defun check (label ok &optional detail)
  (if ok
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A~@[ (~A)~]~%" label detail))))

;;; ---- 1. ISA metadata and coverage -------------------------------------------------------

(let* ((insns (isa-insn-list 'ge))
       (count (length insns))
       (seen (make-hash-table :test 'eql))
       (dups 0)
       (bad-width 0)
       (assigned-mask (make-array 256 :initial-element nil)))
  (dolist (i insns)
    (let ((op (ash (insn-match i) -24)))
      (when (gethash op seen) (incf dups))
      (setf (gethash op seen) i
            (aref assigned-mask op) t)
      (unless (= (insn-mask i) #xFF000000)
        (incf bad-width))))
  (check "declared GE command count = 223" (= count 223) count)
  (check "every declared GE opcode is unique" (= dups 0) dups)
  (check "every declared GE command fixes bits 31..24 only" (= bad-width 0) bad-width)
  ;; Verify exact unassigned opcode set (33 unassigned opcodes).
  (let ((unassigned '(#x03 #x0D #x11 #x29 #x34 #x35 #x39 #x4E #x4F #x52 #x59 #x5A
                      #xB6 #xB7 #xD1 #xED
                      #xEF #xF0 #xF1 #xF2 #xF3 #xF4 #xF5 #xF6 #xF7 #xF8 #xF9 #xFA #xFB #xFC #xFD #xFE #xFF))
        (wrong 0))
    (dotimes (op 256)
      (let* ((want-unassigned (not (null (member op unassigned))))
             (word (logior (ash op 24) #x123456))
             (idx (ge-decode word)))
        (if want-unassigned
            (unless (= idx -1) (incf wrong))
            (unless (and (>= idx 0) (eq (gethash op seen) (nth idx insns))) (incf wrong)))))
    (check "all 256 opcodes classify cleanly (223 assigned, 33 unassigned)" (= wrong 0) wrong)))

;;; ---- 2. Exhaustive encode -> decode -> fields -> listing -> execute roundtrip -----------

(let ((g (make-ge))
      (roundtrip-bad 0)
      (exec-bad 0)
      (listing-bad 0)
      (cases 0))
  (dolist (i (isa-insn-list 'ge))
    (let ((name (insn-name i))
          (op (ash (insn-match i) -24))
          (fields (insn-fields i)))
      ;; Test 3 patterns per command: all zeros, all ones, and alternating bits per field.
      (dolist (mode '(zero ones alt))
        (let ((plist nil))
          (dolist (f fields)
            (let* ((fname (first f))
                   (w (third f))
                   (mask (1- (ash 1 w)))
                   (val (ecase mode
                          (zero 0)
                          (ones mask)
                          (alt (logand #xA5A5A5 mask)))))
              (setq plist (append plist (list (intern (symbol-name fname) :keyword) val)))))
          (let* ((word (apply #'isa-encode 'ge name plist))
                 (idx (ge-decode word))
                 (got (isa-fields-of 'ge name word))
                 (text (isa-listing 'ge word)))
            (incf cases)
            (unless (and (= (ldb (byte 8 24) word) op)
                         (= idx (insn-index i))
                         (equal got plist))
              (incf roundtrip-bad))
            (unless (search (string-downcase (symbol-name name)) text)
              (incf listing-bad))
            (ge-reset g)
            (ge-execute g word)
            (unless (and (= (aref (ge-cmds g) op) word)
                         (= (ge-commands g) 1)
                         (= (ge-unknowns g) 0))
              (incf exec-bad)))))))
  (check "exhaustive 223x3 encode/decode/fields roundtrip" (= roundtrip-bad 0) (list cases roundtrip-bad))
  (check "exhaustive 223x3 isa-listing names command" (= listing-bad 0) listing-bad)
  (check "exhaustive 223x3 ge-execute records raw word" (= exec-bad 0) exec-bad))

;;; ---- 3. DEFINSN direct function vs GE-EXECUTE agreement across all 223 commands ---------

(let ((a (make-ge))
      (b (make-ge))
      (seed 1)
      (differ 0)
      (n 0))
  (flet ((next-rand ()
           (setq seed (ldb (byte 64 0) (+ (* seed 6364136223846793005) 1442695040888963407)))
           (ldb (byte 24 16) seed))
         (snap (g)
           (list (coerce (ge-cmds g) 'list)
                 (ge-pc g) (ge-base g) (ge-offset-addr g) (ge-vaddr g) (ge-iaddr g)
                 (ge-call-sp g) (ge-jump-pending g) (ge-bbox-result g) (ge-halted g)
                 (ge-signal-behavior g) (ge-signal-arg g) (ge-signal-pending g)
                 (ge-finish-arg g) (ge-finish-pending g)
                 (ge-bone-idx g) (ge-world-idx g) (ge-view-idx g) (ge-proj-idx g) (ge-tgen-idx g)
                 (ge-commands g) (ge-draws g) (ge-transfers g) (ge-unknowns g)
                 (ge-call-overflows g) (ge-ret-underflows g))))
    (ge-reset a)
    (ge-reset b)
    (dolist (i (isa-insn-list 'ge))
      (dotimes (k 4)
        (let ((word (logior (insn-match i) (next-rand))))
          (ge-execute a word)
          (funcall (insn-fn i) b word)
          (incf n)
          (unless (equal (snap a) (snap b))
            (incf differ))))))
  (check "DEFINSN direct fn agrees with ge-execute (223x4 words)" (= differ 0) (list n differ)))

;;; ---- 4. Cross-check pspsdk sceGu* bitfield packings against DEFINSN ---------------------

;; VERTEX_TYPE ([PSPSDK] pspgu.h)
(let* ((gu-vtype (logior +gu-texture-16bit+ +gu-color-8888+ +gu-normal-32bitf+
                         +gu-vertex-32bitf+ +gu-weight-8bit+ +gu-index-16bit+
                         (ash 3 14) ; GU_WEIGHTS(4)
                         (ash 2 18) ; GU_VERTICES(3)
                         +gu-transform-2d+))
       (word (logior (ash +ge-cmd-vertex-type+ 24) gu-vtype))
       (enc (isa-encode 'ge 'vertex-type
                        :tex 2 :color 7 :normal 3 :pos 3 :weight 1 :index 2
                        :weights 3 :morphs 2 :through 1)))
  (check "VERTEX_TYPE matches pspsdk GU_* flags" (= word enc) (list word enc)))

;; PRIM ([PSPSDK] sceGuDrawArray.c: (prim << 16) | count)
(check "PRIM matches sceGuDrawArray"
       (= (isa-encode 'ge 'prim :prim +gu-triangle-strip+ :count 384)
          (logior (ash #x04 24) (ash 4 16) 384)))

;; SPLINE ([PSPSDK] sceGuDrawSpline.c: (vedge << 18) | (uedge << 16) | (vcount << 8) | ucount)
(check "SPLINE matches sceGuDrawSpline"
       (= (isa-encode 'ge 'spline :ucount 7 :vcount 5 :uedge 2 :vedge 3)
          (logior (ash #x06 24) (ash 3 18) (ash 2 16) (ash 5 8) 7)))

;; SIGNAL ([PSPSDK] sceGuSignal.c: (mode << 16) | id)
(check "SIGNAL matches sceGuSignal"
       (= (isa-encode 'ge 'signal :behavior 3 :arg #x1234)
          (logior (ash #x0E 24) (ash 3 16) #x1234)))

;; BLEND_MODE ([PSPSDK] sceGuBlendFunc.c: src | (dest << 4) | (op << 8))
(check "BLEND_MODE matches sceGuBlendFunc"
       (= (isa-encode 'ge 'blend-mode :src 2 :dst 3 :op +gu-reverse-subtract+)
          (logior (ash #xDF 24) 2 (ash 3 4) (ash 2 8))))

;; ALPHA_TEST ([PSPSDK] sceGuAlphaFunc.c: func | (val << 8) | (mask << 16))
(check "ALPHA_TEST matches sceGuAlphaFunc"
       (= (isa-encode 'ge 'alpha-test :func +gu-gequal+ :ref #x80 :mask #xFF)
          (logior (ash #xDB 24) 7 (ash #x80 8) (ash #xFF 16))))

;; STENCIL_OP ([PSPSDK] sceGuStencilOp.c: fail | (zfail << 8) | (zpass << 16))
(check "STENCIL_OP matches sceGuStencilOp"
       (= (isa-encode 'ge 'stencil-op :sfail +gu-keep+ :zfail +gu-incr+ :zpass +gu-replace+)
          (logior (ash #xDD 24) 0 (ash 4 8) (ash 2 16))))

;; CLUT_FORMAT ([PSPSDK] sceGuClutMode.c: cpsm | (shift << 2) | (mask << 8) | (csa << 16))
(check "CLUT_FORMAT matches sceGuClutMode"
       (= (isa-encode 'ge 'clut-format :format +gu-psm-8888+ :shift 4 :mask #xFF :offset 12)
          (logior (ash #xC5 24) 3 (ash 4 2) (ash #xFF 8) (ash 12 16))))

;; TEX_MODE ([PSPSDK] sceGuTexMode.c: (maxmips << 16) | (mc << 8) | swizzle)
(check "TEX_MODE matches sceGuTexMode"
       (= (isa-encode 'ge 'tex-mode :swizzle 1 :multi-clut 1 :max-level 5)
          (logior (ash #xC2 24) (ash 5 16) (ash 1 8) 1)))

;; TEX_FUNC ([PSPSDK] sceGuTexFunc.c + sceGuEnable.c: tfx | (tcc << 8) | (frag2x << 16))
(check "TEX_FUNC matches sceGuTexFunc"
       (= (isa-encode 'ge 'tex-func :func +gu-tfx-modulate+ :rgba +gu-tcc-rgba+ :color-double 1)
          (logior (ash #xC9 24) 0 (ash 1 8) (ash 1 16))))

;; CLEAR_MODE ([PSPSDK] sceGuClear.c: ((flags & 7) << 8) | 1)
(check "CLEAR_MODE matches sceGuClear"
       (= (isa-encode 'ge 'clear-mode :enable 1 :color 1 :stencil 1 :depth 1)
          (logior (ash #xD3 24) #x0701)))

;; TRANSFER_SIZE ([PSPSDK] sceGuCopyImage.c: ((h - 1) << 10) | (w - 1))
(check "TRANSFER_SIZE matches sceGuCopyImage"
       (= (isa-encode 'ge 'transfer-size :width-m1 479 :height-m1 271)
          (logior (ash #xEE 24) (ash 271 10) 479)))

;; DITH0 ([PSPSDK] sceGuSetDither.c: 4x4 nibbles)
(check "DITH0 matches sceGuSetDither"
       (= (isa-encode 'ge 'dith0 :c0 #xC :c1 #x0 :c2 #xD :c3 #x1)
          (logior (ash #xE2 24) #x1D0C)))

;; Generated pspsdk enum sanity checks
(check "pspsdk matrix/list enums match pspge.h"
       (and (= +ge-matrix-bone0+ 0) (= +ge-matrix-world+ 8) (= +ge-matrix-view+ 9)
            (= +ge-matrix-projection+ 10) (= +ge-matrix-texgen+ 11)
            (= +ge-list-done+ 0) (= +ge-list-queued+ 1) (= +ge-list-drawing-done+ 2)
            (= +ge-list-stall-reached+ 3) (= +ge-list-cancel-done+ 4)))

(if (= *fails* 0)
    (format t "all ge_isa checks passed~%")
    (error "~D ge_isa checks FAILED" *fails*))
