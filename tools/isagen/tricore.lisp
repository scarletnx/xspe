;;;; tricore.lisp - Infineon TriCore encodings and CSFRs from QEMU target/tricore as src/isa/tricore/gen/
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings:
;;;;   dir      QEMU's target/tricore directory (LGPL-2.1-or-later / GPL-2.0-or-later)
;;;;   version  the pinned QEMU commit string
;;;;   part     opcodes -> src/isa/tricore/gen/opcodes.lisp
;;;;            csfr    -> src/isa/tricore/gen/csfr.lisp
;;;;
;;;; For part=opcodes it reads tricore-opcodes.h:
;;;;   - All MASK_OP_<FMT>_<FIELD>(op) bit-range definitions (single-slice and split immediates)
;;;;   - All 16-bit and 32-bit OPC1_*, OPCM_* and OPC2_* enums
;;;; and writes one
;;;;
;;;;   (deftricoreenc rr.add "d:4 00000000 .. .. s2:4 s1:4 00001011" :bits 32 :fmt :rr)
;;;;
;;;; per instruction (MSB-first bit order, matching definsn in src/core/isa.lisp).
;;;; Split-immediate fields are emitted with numbered slices (off0, off1, off2, off3; disp0, disp1; n0, n1)
;;;; ordered from LSB contribution upward so helper macros reconstruct the exact architecture immediate.
;;;;
;;;; Any overlap between two encodings of the same width, duplicate name, or unmapped OPCM/format is an error.
;;;; Output depends solely on QEMU's headers, so a rerun writes identical bytes.

(in-package :isagen)

;;; ---- helpers ---------------------------------------------------------------

(defun tc-strip-comments (text)
  "TEXT with /* ... */ and // ... comments replaced by spaces (newlines kept)."
  (let ((n (length text)))
    (with-output-to-string (o)
      (let ((i 0))
        (loop while (< i n)
              do (let ((c (char text i)))
                   (cond ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\*))
                          (let ((e (or (search "*/" text :start2 (+ i 2)) (die "tricore: open comment"))))
                            (write-char #\Space o)
                            (loop for k from i below e
                                  do (when (char= (char text k) #\Newline) (write-char #\Newline o)))
                            (setq i (+ e 2))))
                         ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\/))
                          (setq i (or (position #\Newline text :start i) n)))
                         (t (write-char c o) (incf i)))))))))

(defun tc-join-continued (text)
  "Join backslash-newline continuations."
  (let ((n (length text)))
    (with-output-to-string (o)
      (let ((i 0))
        (loop while (< i n)
              do (let ((c (char text i)))
                   (if (and (char= c #\\) (< (1+ i) n) (char= (char text (1+ i)) #\Newline))
                       (incf i 2)
                       (progn (write-char c o) (incf i)))))))))

(defun tc-ident-p (c) (or (alphanumericp c) (char= c #\_)))

(defun tc-kebab (s)
  (substitute #\- #\_ (string-downcase s)))

;;; ---- parse MASK_OP_<FMT>_<FIELD> definitions -------------------------------

(defun tc-find-mask-calls (rhs)
  "Extract all (lo hi) bit ranges from MASK_BITS_SHIFT(op, lo, hi) in RHS, in textual order."
  (let ((out nil) (pos 0) (pat "MASK_BITS_SHIFT("))
    (loop
      (let ((at (search pat rhs :start2 pos)))
        (unless at (return (nreverse out)))
        (let* ((start (+ at (length pat)))
               (end (or (position #\) rhs :start start) (die "tricore: unclosed MASK_BITS_SHIFT in ~A" rhs)))
               (parts (mapcar #'trim (split (subseq rhs start end) ","))))
          (unless (= (length parts) 3) (die "tricore: bad MASK_BITS_SHIFT args in ~A" rhs))
          (push (list (c-integer (second parts) "bit lo")
                      (c-integer (third parts) "bit hi"))
                out)
          (setq pos (1+ end)))))))

(defun tc-parse-formats (text)
  "Parse all MASK_OP_<FMT>_<FIELD>(op) macros from tricore-opcodes.h -> hash FMT -> list of (field . ranges)."
  (let* ((clean (tc-strip-comments (tc-join-continued text)))
         (meta (make-hash-table :test #'equal))
         (fmts (make-hash-table :test #'equal))
         (pending nil))
    (dolist (line (split clean (string #\Newline)))
      (let ((l (trim line)))
        (when (prefixp "#define MASK_OP_" l)
          (let* ((rest (subseq l 16))
                 (lp (position #\( rest))
                 (rp (and lp (position #\) rest :start lp))))
            (when (and lp rp)
              (let* ((macro-name (subseq rest 0 lp))
                     (rhs (trim (subseq rest (1+ rp))))
                     (us (position #\_ macro-name)))
                (when us
                  (let ((fmt (subseq macro-name 0 us))
                        (fld (subseq macro-name (1+ us))))
                    (cond
                      ((string= fmt "META")
                       (setf (gethash (format nil "MASK_OP_~A(op)" macro-name) meta)
                             (tc-find-mask-calls rhs)))
                      ;; Skip _SEXT aliases (same bit slices as unsigned field)
                      ((and (>= (length fld) 5) (string= (subseq fld (- (length fld) 5)) "_SEXT"))
                       nil)
                      (t
                       (push (list fmt fld rhs) pending)))))))))))
    ;; Resolve meta/alias references
    (dolist (p (nreverse pending))
      (destructuring-bind (fmt fld rhs) p
        (let ((ranges
                (cond
                  ((gethash rhs meta))
                  ((prefixp "MASK_OP_ABS_OFF18" rhs)
                   (cdr (assoc "OFF18" (gethash "ABS" fmts) :test #'string=)))
                  (t (tc-find-mask-calls rhs)))))
          (unless ranges (die "tricore: could not parse MASK_OP_~A_~A = ~A" fmt fld rhs))
          (push (cons fld ranges) (gethash fmt fmts)))))
    fmts))

;;; ---- parse enum blocks -----------------------------------------------------

;; QEMU tricore-opcodes.h has four minor comment-vs-enum naming mismatches:
(defparameter *tc-opcm-comment-fixes*
  '(("OPCM_32_BIT_LOGICAL_T" . "OPCM_32_BIT_LOGICAL_T1")
    ("OPCM_32_RR_FLOAT" . "OPCM_32_RR_DIVIDE")
    ("OPCM_32_RRR_FLOAT" . "OPCM_32_RRR_DIVIDE")
    ("OPCM_32_RRR1_MSUBADS_H" . "OPCM_32_RRR1_MSUBAD_H")))

(defun tc-last-opcm-in (s)
  "Return the last OPCM_* identifier occurring inside comment text S, or NIL."
  (let ((best nil) (pos 0))
    (loop
      (let ((at (search "OPCM_" s :start2 pos)))
        (unless at (return best))
        (let ((e at))
          (loop while (and (< e (length s)) (tc-ident-p (char s e))) do (incf e))
          (setq best (subseq s at e) pos e))))))

(defun tc-trim-ws (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun tc-parse-enum-items (body)
  "Parse NAME = VALUE entries inside an enum body -> list of (name . int)."
  (let ((clean (tc-strip-comments body)) (out nil))
    (dolist (piece (split clean ","))
      (let* ((p (tc-trim-ws piece))
             (eqp (position #\= p)))
        (when eqp
          (let ((name (tc-trim-ws (subseq p 0 eqp)))
                (val (tc-trim-ws (subseq p (1+ eqp)))))
            (when (and (plusp (length name)) (plusp (length val)))
              (push (cons name (c-integer val (format nil "enum ~A" name))) out))))))
    (nreverse out)))

(defun tc-parse-enums (text)
  "Extract all enum blocks with their preceding comments -> list of (opcm-or-nil . items)."
  (let ((n (length text)) (i 0) (blocks nil) (last-end 0))
    (loop while (< i n)
          do (let ((at (search "enum" text :start2 i)))
               (unless at (return (nreverse blocks)))
               (if (and (or (= at 0) (not (tc-ident-p (char text (1- at)))))
                        (< (+ at 4) n) (not (tc-ident-p (char text (+ at 4)))))
                   (let* ((lb (position #\{ text :start (+ at 4)))
                          (rb (and lb (position #\} text :start lb))))
                     (unless (and lb rb) (die "tricore: unclosed enum"))
                     (let ((between (subseq text last-end at))
                           (items (tc-parse-enum-items (subseq text (1+ lb) rb))))
                       (push (cons (tc-last-opcm-in between) items) blocks)
                       (setq last-end (1+ rb) i (1+ rb))))
                   (setq i (+ at 4)))))))

(defun tc-split-enum-name (name)
  "Split OPC1_16_SRC_ADD or OPC2_32_BO_LD_W_SHORTOFF (also QEMU's OP2_/OPC_ typos)
   -> (values kind bits fmt rest)."
  (let* ((u1 (or (position #\_ name) (die "tricore: bad enum name ~A" name)))
         (kind (subseq name 0 u1))
         (u2 (or (position #\_ name :start (1+ u1)) (die "tricore: bad enum name ~A" name)))
         (bits (c-integer (subseq name (1+ u1) u2) "bits"))
         (u3 (or (position #\_ name :start (1+ u2)) (die "tricore: bad enum name ~A" name)))
         (fmt (subseq name (1+ u2) u3))
         (rest (subseq name (1+ u3))))
    (values kind bits fmt rest)))

;;; ---- build encoding string -------------------------------------------------

(defun tc-build-enc (bits fmt mask match fmts)
  "Build MSB-first definsn encoding string for BITS-wide TriCore instruction of FMT."
  (let ((fields (or (gethash fmt fmts) (die "tricore: unknown format ~A" fmt)))
        (owner (make-array bits :initial-element nil))) ; LSB-0 indexed (0..bits-1)
    (dolist (f fields)
      (let ((fname (car f)) (ranges (cdr f)))
        (unless (string= fname "OP2")
          (let ((base (tc-kebab fname))
                (multi (> (length ranges) 1)))
            (loop for r in ranges for k from 0
                  do (let ((sname (if multi (format nil "~A~D" base k) base)))
                       (loop for b from (first r) to (second r)
                             do (when (logbitp b mask)
                                  (die "tricore: ~A field ~A bit ~D overlaps mask" fmt sname b))
                                (when (aref owner b)
                                  (die "tricore: ~A field ~A bit ~D overlaps ~A" fmt sname b (aref owner b)))
                                (setf (aref owner b) sname))))))))
    (let ((parts nil) (b (1- bits)))
      (loop while (>= b 0)
            do (cond
                 ((logbitp b mask)
                  (push (with-output-to-string (s)
                          (loop while (and (>= b 0) (logbitp b mask))
                                do (write-char (if (logbitp b match) #\1 #\0) s) (decf b)))
                        parts))
                 ((aref owner b)
                  (let ((f (aref owner b)) (hi b))
                    (loop while (and (>= b 0) (equal (aref owner b) f)) do (decf b))
                    (push (format nil "~A:~D" f (- hi b)) parts)))
                 (t
                  (push (with-output-to-string (s)
                          (loop while (and (>= b 0) (not (logbitp b mask)) (null (aref owner b)))
                                do (write-char #\. s) (decf b)))
                        parts))))
      (format nil "~{~A~^ ~}" (nreverse parts)))))

(defstruct (tc-insn (:constructor make-tc-insn (name bits fmt mask match enc)))
  name bits fmt mask match enc)

(defun tc-emit-opcodes (dir version)
  (let* ((text (file-string (format nil "~A/tricore-opcodes.h" dir)))
         (fmts (tc-parse-formats text))
         (blocks (tc-parse-enums text))
         (opcm (make-hash-table :test #'equal))
         (insns nil))
    (loop for blk in blocks for idx from 0
          do (let ((cmt-opcm (car blk)) (items (cdr blk)))
               (if (or (= idx 0) (= idx 3))
                   ;; Primary op1 enums (16-bit and 32-bit)
                   (dolist (it items)
                     (let ((nm (car it)) (val (cdr it)))
                       (multiple-value-bind (kind bits fmt rest) (tc-split-enum-name nm)
                         (cond
                           ((string= kind "OPCM")
                            (setf (gethash nm opcm) (list bits fmt val)))
                           ((string= kind "OPC1")
                            (let* ((op1-mask (cond ((string= fmt "SRRS") #x3F)
                                                   ((string= fmt "BRN") #x7F)
                                                   (t #xFF)))
                                   (match (logand val op1-mask))
                                   (iname (format nil "~A.~A" (tc-kebab fmt) (tc-kebab rest)))
                                   (enc (tc-build-enc bits fmt op1-mask match fmts)))
                              (push (make-tc-insn iname bits fmt op1-mask match enc) insns)))
                           (t (die "tricore: unexpected primary enum ~A" nm))))))
                   ;; Secondary op2 enum belonging to an OPCM group
                   (let* ((key (or (cdr (assoc cmt-opcm *tc-opcm-comment-fixes* :test #'string=))
                                   cmt-opcm))
                          (parent (or (gethash key opcm)
                                      (die "tricore: block ~D references unknown OPCM ~A" idx cmt-opcm)))
                          (op1 (third parent)))
                     (dolist (it items)
                       (let ((nm (car it)) (val (cdr it)))
                         (multiple-value-bind (kind bits fmt rest) (tc-split-enum-name nm)
                           (unless (member kind '("OPC2" "OP2" "OPC") :test #'string=)
                             (die "tricore: unexpected secondary enum ~A" nm))
                           (let* ((op1-mask (cond ((string= fmt "SRRS") #x3F)
                                                  ((string= fmt "BRN") #x7F)
                                                  (t #xFF)))
                                  (fdef (or (gethash fmt fmts) (die "tricore: unknown fmt ~A" fmt)))
                                  (op2-r (or (cdr (assoc "OP2" fdef :test #'string=))
                                             (die "tricore: format ~A has no OP2" fmt)))
                                  (lo (first (first op2-r)))
                                  (hi (second (first op2-r)))
                                  (w (1+ (- hi lo)))
                                  (op2-mask (ash (1- (ash 1 w)) lo))
                                  (mask (logior op1-mask op2-mask))
                                  (match (logior (logand op1 op1-mask) (ash val lo)))
                                  (iname (format nil "~A.~A" (tc-kebab fmt) (tc-kebab rest)))
                                  (enc (tc-build-enc bits fmt mask match fmts)))
                             (when (>= val (ash 1 w))
                               (die "tricore: ~A op2 ~X exceeds ~D bits" nm val w))
                             (push (make-tc-insn iname bits fmt mask match enc) insns)))))))))
    (setq insns (nreverse insns))
    ;; Verify zero duplicate names and zero overlaps per width
    (let ((names (make-hash-table :test #'equal)))
      (dolist (x insns)
        (when (gethash (tc-insn-name x) names)
          (die "tricore: duplicate instruction name ~A" (tc-insn-name x)))
        (setf (gethash (tc-insn-name x) names) t)))
    (dolist (bits '(16 32))
      (let ((sub (remove-if-not (lambda (x) (= (tc-insn-bits x) bits)) insns)))
        (loop for (a . rest) on sub
              do (dolist (b rest)
                   (when (zerop (logand (logxor (tc-insn-match a) (tc-insn-match b))
                                        (tc-insn-mask a) (tc-insn-mask b)))
                     (die "tricore: ~D-bit overlap between ~A and ~A"
                          bits (tc-insn-name a) (tc-insn-name b)))))))
    (emit-line ";;;; opcodes.lisp - Infineon TriCore 16- and 32-bit instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (tricore.lisp) from QEMU ~A,~%" version)
    (emit-line ";;;; target/tricore/tricore-opcodes.h [QEMU-TRICORE].")
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target tricore-regen")
    (emit-line ";;;; (src/isa/tricore/README.md). Each form gives the 16- or 32-bit word MSB first.")
    (emit-line)
    (emit-line "(in-package :isa.tricore)")
    (emit-line)
    (dolist (x insns)
      (emit "(deftricoreenc ~A \"~A\" :bits ~D :fmt :~A)~%"
            (tc-insn-name x) (tc-insn-enc x) (tc-insn-bits x) (tc-kebab (tc-insn-fmt x))))))

;;; ---- parse target/tricore/csfr.h.inc ---------------------------------------

(defun tc-emit-csfr (dir version)
  (let* ((clean (tc-strip-comments (file-string (format nil "~A/csfr.h.inc" dir))))
         (entries nil))
    (dolist (line (split clean (string #\Newline)))
      (let ((l (trim line)))
        (when (and (>= (length l) 2) (find (char l 0) "ARE") (char= (char l 1) #\())
          (let* ((acc (ecase (char l 0) (#\A "all") (#\R "ro") (#\E "endinit")))
                 (rp (or (position #\) l) (die "tricore: bad csfr line: ~A" l)))
                 (parts (mapcar #'trim (split (subseq l 2 rp) ","))))
            (unless (= (length parts) 3) (die "tricore: bad csfr args: ~A" l))
            (let* ((off (c-integer (first parts) "csfr offset"))
                   (name (tc-kebab (second parts)))
                   (fraw (third parts))
                   (feat (if (prefixp "TRICORE_FEATURE_" fraw)
                             (format nil "tc~A" (string-downcase (subseq fraw 16)))
                             (die "tricore: unknown feature ~A" fraw))))
              (push (list name off acc feat) entries))))))
    (setq entries (nreverse entries))
    (emit-line ";;;; csfr.lisp - Infineon TriCore Core Special Function Registers (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (tricore.lisp) from QEMU ~A,~%" version)
    (emit-line ";;;; target/tricore/csfr.h.inc [QEMU-TRICORE].")
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target tricore-regen.")
    (emit-line)
    (emit-line "(in-package :isa.tricore)")
    (emit-line)
    (dolist (e entries)
      (emit "(deftricorecsfr ~A #x~4,'0X :access :~A :since :~A)~%"
            (first e) (second e) (third e) (fourth e)))))

(defun tricore ()
  (let ((dir (need-setting "dir"))
        (version (need-setting "version"))
        (part (need-setting "part")))
    (cond ((string= part "opcodes") (tc-emit-opcodes dir version))
          ((string= part "csfr") (tc-emit-csfr dir version))
          (t (die "tricore: unknown part ~A (expected opcodes or csfr)" part)))))

(tricore)
