;;;; c6x.lisp - the TI TMS320C6000 (C6x) opcode table of GNU binutils as src/isa/c6x/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (binutils source tree, GPL-3.0-or-later), version (the binutils version), targets
;;;; (NAME:FLAG,... separated by "/"). It reads include/opcode/tic6x.h (TIC6X_INSN_* bitmasks),
;;;; include/opcode/tic6x-insn-formats.h (32-bit FMT definitions) and
;;;; include/opcode/tic6x-opcode-table.h (INSN/INSNE entries), and writes one
;;;;
;;;;   (defc6xenc add.l_si_xsi_si "creg:3 z:1 dst:5 src2:5 src1:5 x:1 0000011 11000 s:1 p:1"
;;;;     :pred t :fu :l :pipe :1cycle :in (:c62x :c64x :c64xp :c67x :c674x)
;;;;     :syntax "add.L")
;;;;
;;;; per canonical non-macro 32-bit instruction encoding of the requested targets.
;;;;
;;;; Pattern layout (MSB first, definsn notation of src/core/isa.lisp):
;;;;   All 32 bits of the little-endian C6x instruction word. Predicated formats (CFLDS*) carry
;;;;   creg:3 (bits 31..29) and z:1 (bit 28) and emit :pred t; unpredicated formats (NFLDS* or
;;;;   C64x+ 0001-prefixed extensions) emit :pred nil. Bit 0 is always p:1 (parallel execution bit).
;;;;
;;;; Pure assembler macros (TIC6X_FLAG_MACRO) are omitted. So are the 16-bit compact C64x+
;;;; formats: src/isa/c6x/compact.lisp gives the 32-bit instruction of each;
;;;; alternate entries sharing an identical (mask, match) are recorded in :also.
;;;;
;;;; The output depends only on the headers, so a rerun gives identical bytes.

(in-package :isagen)

;;; ---- C source cleaning & argument parsing ----

(defun c6x-strip-c (text)
  "Join backslash-newline continuations and replace C comments with spaces."
  (let* ((n (length text))
         (joined (with-output-to-string (o)
                   (let ((i 0))
                     (loop while (< i n) do
                       (let ((c (char text i)))
                         (if (and (char= c #\\) (< (1+ i) n) (char= (char text (1+ i)) #\Newline))
                             (incf i 2)
                             (progn (write-char c o) (incf i)))))))))
    (let ((m (length joined)))
      (with-output-to-string (o)
        (let ((i 0))
          (loop while (< i m) do
            (let ((c (char joined i)))
              (cond
                ((and (char= c #\/) (< (1+ i) m) (char= (char joined (1+ i)) #\*))
                 (let ((e (or (search "*/" joined :start2 (+ i 2)) (die "open block comment"))))
                   (write-char #\Space o)
                   (setq i (+ e 2))))
                ((and (char= c #\/) (< (1+ i) m) (char= (char joined (1+ i)) #\/))
                 (let ((nl (position #\Newline joined :start i)))
                   (write-char #\Newline o)
                   (setq i (if nl (1+ nl) m))))
                (t (write-char c o) (incf i))))))))))

(defun c6x-trim (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun c6x-ws-p (c)
  (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline) (char= c #\Return)))

(defun c6x-ident-char-p (c)
  (or (alphanumericp c) (char= c #\_)))

(defun c6x-find-matching-paren (text open-pos)
  (let ((n (length text)) (i open-pos) (depth 0))
    (loop while (< i n) do
      (let ((c (char text i)))
        (cond
          ((char= c #\() (incf depth))
          ((char= c #\))
           (decf depth)
           (when (= depth 0) (return-from c6x-find-matching-paren i)))))
      (incf i))
    (die "unmatched '(' at offset ~D" open-pos)))

(defun c6x-split-args (str)
  (let ((n (length str)) (i 0) (start 0) (depth 0) (out nil))
    (loop while (< i n) do
      (let ((c (char str i)))
        (cond
          ((char= c #\() (incf depth))
          ((char= c #\)) (decf depth))
          ((and (char= c #\,) (= depth 0))
           (push (c6x-trim (subseq str start i)) out)
           (setq start (1+ i)))))
      (incf i))
    (let ((tail (c6x-trim (subseq str start n))))
      (when (> (length tail) 0) (push tail out)))
    (nreverse out)))

(defun c6x-parse-int (s)
  (let ((s (c6x-trim s)))
    (cond
      ((and (>= (length s) 2) (or (prefixp "0x" s) (prefixp "0X" s)))
       (parse-integer s :start 2 :radix 16))
      (t (parse-integer s :radix 10)))))

;;; ---- Parse include/opcode/tic6x.h (TIC6X_INSN_* bitmasks) ----

(defun c6x-parse-isa-flags (text)
  (let ((ht (make-hash-table :test #'equal))
        (lines (split (c6x-strip-c text) (string #\Newline))))
    (dolist (line lines)
      (let ((tr (c6x-trim line)))
        (when (prefixp "#define" tr)
          (let* ((rest (c6x-trim (subseq tr 7)))
                 (sp (position-if #'c6x-ws-p rest)))
            (when sp
              (let ((name (subseq rest 0 sp))
                    (val (c6x-trim (subseq rest sp))))
                (when (prefixp "TIC6X_INSN_" name)
                  (let ((key (subseq name 11)))
                    (when (or (prefixp "0x" val) (prefixp "0X" val))
                      (setf (gethash key ht) (c6x-parse-int val)))))))))))
    ;; Composite alias from tic6x-opcode-table.h
    (setf (gethash "C64X_AND_C67X" ht)
          (logior (or (gethash "C64X" ht) 0) (or (gethash "C67X" ht) 0)))
    ht))

;;; ---- Parse include/opcode/tic6x-insn-formats.h ----

(defstruct c6x-fmt
  name
  opcode
  mask
  predp
  fields) ; list of (name-str pos width)

(defun c6x-parse-flds (fstr)
  "Extract (values predp field-list) from a CFLDS*/NFLDS* expression."
  (let* ((tr (c6x-trim fstr))
         (predp (prefixp "CFLDS" tr))
         (flds (cond
                 (predp (list (list "p" 0 1) (list "creg" 29 3) (list "z" 28 1)))
                 ((prefixp "NFLDS" tr) (list (list "p" 0 1)))
                 (t nil)))
         (n (length tr)) (i 0))
    (loop while (< i n) do
      (let ((at (search "FLD(" tr :start2 i)))
        (unless at (return))
        (if (and (> at 0) (c6x-ident-char-p (char tr (1- at))))
            (setq i (+ at 4))
            (let* ((lp (+ at 3))
                   (rp (c6x-find-matching-paren tr lp))
                   (args (c6x-split-args (subseq tr (1+ lp) rp))))
              (push (list (first args) (c6x-parse-int (second args)) (c6x-parse-int (third args))) flds)
              (setq i (1+ rp))))))
    (values predp (nreverse flds))))

(defun c6x-parse-formats (clean-text)
  "Return hash table mapping format name -> c6x-fmt for all 32-bit FMT entries."
  (let ((ht (make-hash-table :test #'equal))
        (n (length clean-text)) (i 0))
    (loop while (< i n) do
      (let ((at (search "FMT(" clean-text :start2 i)))
        (unless at (return))
        (if (and (> at 0) (c6x-ident-char-p (char clean-text (1- at))))
            (setq i (+ at 4))
            (let* ((lp (+ at 3))
                   (rp (c6x-find-matching-paren clean-text lp))
                   (args (c6x-split-args (subseq clean-text (1+ lp) rp)))
                   (name (first args))
                   (width (c6x-parse-int (second args))))
              (when (= width 32)
                (let ((op (c6x-parse-int (third args)))
                      (mk (c6x-parse-int (fourth args))))
                  (multiple-value-bind (predp flds) (c6x-parse-flds (fifth args))
                    (setf (gethash name ht)
                          (make-c6x-fmt :name name :opcode op :mask mk :predp predp :fields flds)))))
              (setq i (1+ rp))))))
    ;; Two format aliases defined at top of tic6x-opcode-table.h
    (setf (gethash "nfu_s_branch_nop_cst" ht) (gethash "s_branch_nop_cst" ht))
    (setf (gethash "s_l_1_or_2_src" ht) (gethash "l_1_or_2_src" ht))
    ht))

;;; ---- Parse include/opcode/tic6x-opcode-table.h ----

(defstruct c6x-raw
  mnem
  extra
  fu
  pipe ; pipeline type: the delay slots of the results
  fmt-name
  isa
  flags
  fmask
  match
  predp
  free-fields) ; list of (name-str pos width)

(defun c6x-parse-fixes (fix-str)
  "Extract all FIX(name, val) and single-value RAN(name, v, v) pairs -> alist of (name . val)."
  (let ((n (length fix-str)) (i 0) (out nil))
    (loop while (< i n) do
      (let ((at-fix (search "FIX(" fix-str :start2 i))
            (at-ran (search "RAN(" fix-str :start2 i)))
        (cond
          ((and (null at-fix) (null at-ran)) (return))
          ((and at-fix (or (null at-ran) (< at-fix at-ran)))
           (if (and (> at-fix 0) (c6x-ident-char-p (char fix-str (1- at-fix))))
               (setq i (+ at-fix 4))
               (let* ((lp (+ at-fix 3))
                      (rp (c6x-find-matching-paren fix-str lp))
                      (args (c6x-split-args (subseq fix-str (1+ lp) rp))))
                 (push (cons (first args) (c6x-parse-int (second args))) out)
                 (setq i (1+ rp)))))
          (t
           (if (and (> at-ran 0) (c6x-ident-char-p (char fix-str (1- at-ran))))
               (setq i (+ at-ran 4))
               (let* ((lp (+ at-ran 3))
                      (rp (c6x-find-matching-paren fix-str lp))
                      (args (c6x-split-args (subseq fix-str (1+ lp) rp)))
                      (lo (c6x-parse-int (second args)))
                      (hi (c6x-parse-int (third args))))
                 (when (= lo hi)
                   (push (cons (first args) lo) out))
                 (setq i (1+ rp))))))))
    (nreverse out)))

(defun c6x-parse-opcodes (clean-text fmt-ht isa-ht)
  (let ((n (length clean-text)) (i 0) (out nil))
    (loop while (< i n) do
      (let ((c (char clean-text i)))
        (if (and (char= c #\I)
                 (or (= i 0) (not (c6x-ident-char-p (char clean-text (1- i))))))
            (let ((j i))
              (loop while (and (< j n) (c6x-ident-char-p (char clean-text j))) do (incf j))
              (let ((tok (subseq clean-text i j)))
                (if (or (string= tok "INSN") (string= tok "INSNE"))
                    (let ((k j))
                      (loop while (and (< k n) (c6x-ws-p (char clean-text k))) do (incf k))
                      (if (and (< k n) (char= (char clean-text k) #\())
                          (let* ((rp (c6x-find-matching-paren clean-text k))
                                 (args (c6x-split-args (subseq clean-text (1+ k) rp)))
                                 (is-e (string= tok "INSNE"))
                                 (mnem (first args))
                                 (extra (if is-e (second args) ""))
                                 (off (if is-e 1 0))
                                 (fu (nth (+ 1 off) args))
                                 (fmt-suffix (nth (+ 2 off) args))
                                 (pipe (nth (+ 3 off) args))
                                 (isa-str (nth (+ 4 off) args))
                                 (flags-str (nth (+ 5 off) args))
                                 (fix-str (nth (+ 6 off) args))
                                 (fkey (format nil "~A_~A" fu fmt-suffix))
                                 (fmt (gethash fkey fmt-ht)))
                            (when (and fmt (not (search "TIC6X_FLAG_MACRO" flags-str)))
                              (let* ((isa-val (or (gethash isa-str isa-ht)
                                                  (die "unknown TI C6x ISA ~S" isa-str)))
                                     (mk (c6x-fmt-mask fmt))
                                     (op (c6x-fmt-opcode fmt))
                                     (fixes (c6x-parse-fixes fix-str))
                                     (pinned nil))
                                (dolist (fx fixes)
                                  (let ((fld (find (car fx) (c6x-fmt-fields fmt) :key #'first :test #'string=)))
                                    (unless fld (die "unknown field ~A in format ~A" (car fx) fkey))
                                    (let* ((pos (second fld))
                                           (w (third fld))
                                           (fmask (ash (1- (ash 1 w)) pos)))
                                      (setq mk (logior mk fmask))
                                      (setq op (logior op (ash (logand (cdr fx) (1- (ash 1 w))) pos)))
                                      (push (car fx) pinned))))
                                (let* ((free (remove-if (lambda (f)
                                                          (or (member (first f) pinned :test #'string=)
                                                              ;; Also drop fields fully covered by format's own mask
                                                              (= (logand mk (ash (1- (ash 1 (third f))) (second f)))
                                                                 (ash (1- (ash 1 (third f))) (second f)))))
                                                        (c6x-fmt-fields fmt)))
                                       (predp (and (c6x-fmt-predp fmt)
                                                   (find "creg" free :key #'first :test #'string=)
                                                   (find "z" free :key #'first :test #'string=)
                                                   t)))
                                  (push (make-c6x-raw :mnem mnem :extra extra :fu fu :pipe pipe :fmt-name fkey
                                                      :isa isa-val :flags flags-str
                                                      :fmask mk :match (logand op mk)
                                                      :predp predp :free-fields free)
                                        out))))
                            (setq i (1+ rp)))
                          (setq i j)))
                    (setq i j))))
            (incf i))))
    (nreverse out)))

;;; ---- Pattern builder, targets and deduplication ----

(defun c6x-pattern-string (e)
  "Build MSB-first 32-bit definsn pattern string from E's fixed mask/match and free fields."
  (let ((fmask (c6x-raw-fmask e))
        (match (c6x-raw-match e))
        (owners (make-array 32 :initial-element nil)))
    (dolist (fld (c6x-raw-free-fields e))
      (let ((name (string-downcase (first fld)))
            (pos (second fld))
            (w (third fld)))
        (dotimes (k w)
          (unless (logbitp (+ pos k) fmask)
            (setf (aref owners (+ pos k)) name)))))
    (let ((parts nil) (bit 31))
      (loop while (>= bit 0) do
        (cond
          ((logbitp bit fmask)
           (let ((s (with-output-to-string (o)
                      (loop while (and (>= bit 0) (logbitp bit fmask)) do
                        (write-char (if (logbitp bit match) #\1 #\0) o)
                        (decf bit)))))
             (push s parts)))
          ((aref owners bit)
           (let ((nm (aref owners bit)) (cnt 0))
             (loop while (and (>= bit 0) (not (logbitp bit fmask))
                              (equal (aref owners bit) nm)) do
               (incf cnt) (decf bit))
             (push (format nil "~A:~D" nm cnt) parts)))
          (t
           (let ((s (with-output-to-string (o)
                      (loop while (and (>= bit 0) (not (logbitp bit fmask))
                                       (null (aref owners bit))) do
                        (write-char #\. o)
                        (decf bit)))))
             (push s parts)))))
      (format nil "~{~A~^ ~}" (nreverse parts)))))

(defun c6x-parse-targets (spec isa-ht)
  (let ((out nil))
    (dolist (part (split spec "/"))
      (let ((tr (c6x-trim part)))
        (when (> (length tr) 0)
          (let* ((fields (split tr ":"))
                 (name (first fields))
                 (flags (split (second fields) ","))
                 (mask 0))
            (dolist (f flags)
              (let* ((ft (c6x-trim f))
                     (v (gethash ft isa-ht)))
                (unless v (die "unknown target ISA flag ~S" ft))
                (setq mask (logior mask v))))
            (push (list (intern (string-upcase name) :keyword) mask name) out)))))
    (nreverse out)))

(defstruct c6x-enc
  name
  fu
  pipe
  predp
  fmask
  match
  pattern
  syntax
  models
  also)

(defun c6x-base-name (e)
  (if (> (length (c6x-raw-extra e)) 0)
      (format nil "~A.~A" (c6x-raw-mnem e) (c6x-raw-extra e))
      (format nil "~A.~A" (c6x-raw-mnem e) (c6x-raw-fu e))))

(defun c6x-collect-encodings (raw-list targets)
  (let ((by-key (make-hash-table :test #'equal))
        (order nil))
    (dolist (e raw-list)
      (let ((hit nil))
        (dolist (tg targets)
          (when (/= (logand (c6x-raw-isa e) (second tg)) 0)
            (push (first tg) hit)))
        (setq hit (nreverse hit))
        (when hit
          (let* ((key (list (c6x-raw-fmask e) (c6x-raw-match e)))
                 (cur (gethash key by-key))
                 (syn (format nil "~A.~A" (c6x-raw-mnem e) (string-upcase (c6x-raw-fu e)))))
            (if cur
                (progn
                  (dolist (m hit)
                    (unless (member m (c6x-enc-models cur))
                      (setf (c6x-enc-models cur) (append (c6x-enc-models cur) (list m)))))
                  (unless (or (string= syn (c6x-enc-syntax cur))
                              (member syn (c6x-enc-also cur) :test #'string=))
                    (setf (c6x-enc-also cur) (append (c6x-enc-also cur) (list syn)))))
                (let ((enc (make-c6x-enc
                            :name (c6x-base-name e)
                            :fu (c6x-raw-fu e)
                            :pipe (c6x-raw-pipe e)
                            :predp (c6x-raw-predp e)
                            :fmask (c6x-raw-fmask e)
                            :match (c6x-raw-match e)
                            :pattern (c6x-pattern-string e)
                            :syntax syn
                            :models hit
                            :also nil)))
                  (setf (gethash key by-key) enc)
                  (push enc order)))))))
    (let ((all (nreverse order))
          (used (make-hash-table :test #'equal)))
      (dolist (enc all)
        (let* ((base (c6x-enc-name enc))
               (cnt (1+ (gethash base used 0))))
          (setf (gethash base used) cnt)
          (setf (c6x-enc-name enc)
                (if (= cnt 1) base (format nil "~A.~D" base cnt)))))
      all)))

(defun c6x-main ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (targets-spec (need-setting "targets"))
         (h-text (file-string (format nil "~A/include/opcode/tic6x.h" dir)))
         (fmt-text (file-string (format nil "~A/include/opcode/tic6x-insn-formats.h" dir)))
         (opc-text (file-string (format nil "~A/include/opcode/tic6x-opcode-table.h" dir)))
         (isa-ht (c6x-parse-isa-flags h-text))
         (fmt-ht (c6x-parse-formats (c6x-strip-c fmt-text)))
         (raw-list (c6x-parse-opcodes (c6x-strip-c opc-text) fmt-ht isa-ht))
         (targets (c6x-parse-targets targets-spec isa-ht))
         (encs (c6x-collect-encodings raw-list targets)))
    (emit-line ";;;; opcodes.lisp - TI TMS320C6000 (C6x) instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (c6x.lisp) from GNU binutils ~A,~%" version)
    (emit-line ";;;; include/opcode/tic6x*.h (GPL-3.0-or-later) [BINUTILS],")
    (emit ";;;; for the targets ~{~A~^ ~}.~%" (mapcar #'third targets))
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target c6x-regen")
    (emit-line ";;;; (src/isa/c6x/README.md).")
    (emit-line "")
    (emit-line "(in-package :isa.c6x)")
    (emit-line "")
    (dolist (enc encs)
      (emit "(defc6xenc ~A ~S :pred ~A :fu :~A :pipe :~A :in (~{:~A~^ ~})"
            (c6x-enc-name enc)
            (c6x-enc-pattern enc)
            (if (c6x-enc-predp enc) "t" "nil")
            (c6x-enc-fu enc)
            (substitute #\- #\_ (c6x-enc-pipe enc))
            (mapcar (lambda (k) (string-downcase (symbol-name k))) (c6x-enc-models enc)))
      (emit-line "")
      (emit "  :syntax ~S" (c6x-enc-syntax enc))
      (when (c6x-enc-also enc)
        (emit-line "")
        (emit "  :also (~{~S~^ ~})" (c6x-enc-also enc)))
      (emit-line ")"))))

(c6x-main)
