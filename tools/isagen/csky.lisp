;;;; csky.lisp - the C-SKY opcode tables of GNU binutils as src/isa/csky/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (binutils source tree, GPL-3.0-or-later), version (the binutils version), targets
;;;; (NAME:ABI:FLAG,... separated by "/"). It reads include/opcode/csky.h for the CSKY*_ISA_* bitmasks and
;;;; opcodes/csky-opc.h for OPRND_MASK_* plus csky_v1_opcodes[] (ABIv1, 16-bit) and csky_v2_opcodes[] (ABIv2,
;;;; mixed 16-bit and 32-bit), and writes one
;;;;
;;;;   (defcskyenc addu.16 "011000 o0:4 o1:4 00 ................" :len 2
;;;;     :in (:ck801 :ck802 :ck803 :ck807 :ck810 :ck860)
;;;;     :syntax "addu GREG0_15, GREG0_15")
;;;;
;;;; per canonical instruction encoding of the requested targets.
;;;;
;;;; Pattern layout (MSB first, definsn notation of src/core/isa.lisp):
;;;;   ABIv1 (ck610, 16-bit ISA): 16 bits, :len 2.
;;;;   ABIv2 (ck801..ck860, 32-bit ISA): 16-bit instructions sit in bits 31..16 with 16 don't-care bits
;;;;   (................) in bits 15..0 and :len 2; 32-bit instructions occupy all 32 bits with :len 4.
;;;;
;;;; Field names: each operand with a non-zero mask gets o0, o1, o2, ... in binutils' operand order. When an
;;;; operand's mask spans multiple disjoint bit ranges, its contiguous runs are named o0a, o0b, ... MSB first.
;;;;
;;;; GAS relaxation pseudo-instructions (jbr/jbt/jbf/jbsr, v2 bgeni/rotlc/not, extended-lrw 0x0000 and IMM32b
;;;; expansion arms) are omitted, as are same-mnemonic strict-subset shorthand arms (such as 0-offset ld.w (rx)
;;;; shadowed by ld.w (rx, imm)). Alternate spellings sharing the exact (abi, width, fixed-mask, match) are
;;;; recorded in :also on the first entry.
;;;;
;;;; The output depends only on the headers, so a rerun gives identical bytes.

(in-package :isagen)

;;; ---- C source cleaning & simple token helpers ----

(defun csky-strip-c (text)
  "Join backslash-newline continuations and replace C comments with spaces (keeping strings intact)."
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
                ((char= c #\")
                 (let ((j (1+ i)))
                   (loop while (and (< j m) (char/= (char joined j) #\")) do
                     (when (char= (char joined j) #\\) (incf j))
                     (incf j))
                   (write-string (subseq joined i (min m (1+ j))) o)
                   (setq i (1+ j))))
                (t (write-char c o) (incf i))))))))))

(defun csky-ws-p (c)
  (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline) (char= c #\Return)))

(defun csky-ident-char-p (c)
  (or (alphanumericp c) (char= c #\_)))

(defun csky-find-matching-paren (text open-pos)
  "Index of the ')' matching '(' at OPEN-POS, respecting double-quoted strings."
  (let ((n (length text)) (i open-pos) (depth 0) (in-str nil))
    (loop while (< i n) do
      (let ((c (char text i)))
        (cond
          ((and (char= c #\") (or (= i 0) (char/= (char text (1- i)) #\\)))
           (setq in-str (not in-str)))
          ((not in-str)
           (cond
             ((char= c #\() (incf depth))
             ((char= c #\))
              (decf depth)
              (when (= depth 0) (return-from csky-find-matching-paren i)))))))
      (incf i))
    (die "unmatched '(' at offset ~D" open-pos)))

(defun csky-trim (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun csky-split-args (str)
  "Split comma-separated macro arguments at parenthesis depth 0."
  (let ((n (length str)) (i 0) (start 0) (depth 0) (in-str nil) (out nil))
    (loop while (< i n) do
      (let ((c (char str i)))
        (cond
          ((and (char= c #\") (or (= i 0) (char/= (char str (1- i)) #\\)))
           (setq in-str (not in-str)))
          ((not in-str)
           (cond
             ((char= c #\() (incf depth))
             ((char= c #\)) (decf depth))
             ((and (char= c #\,) (= depth 0))
              (push (csky-trim (subseq str start i)) out)
              (setq start (1+ i)))))))
      (incf i))
    (let ((tail (csky-trim (subseq str start n))))
      (when (> (length tail) 0) (push tail out)))
    (nreverse out)))

(defun csky-unquote (s)
  (let ((s (csky-trim s)))
    (if (and (>= (length s) 2) (char= (char s 0) #\") (char= (char s (1- (length s))) #\"))
        (subseq s 1 (1- (length s)))
        (die "expected quoted string, got ~S" s))))

(defun csky-parse-int (s)
  (let ((s (csky-trim s)))
    (cond
      ((and (>= (length s) 2) (or (prefixp "0x" s) (prefixp "0X" s)))
       (parse-integer s :start 2 :radix 16))
      (t (parse-integer s :radix 10)))))

;;; ---- Parse include/opcode/csky.h (ISA bitmasks) ----

(defun csky-parse-isa-flags (text)
  "Return hash table mapping CSKY*_ISA_* string names to uint64 bitmasks."
  (let ((ht (make-hash-table :test #'equal))
        (lines (split (csky-strip-c text) (string #\Newline))))
    (dolist (line lines)
      (let ((tr (csky-trim line)))
        (when (prefixp "#define" tr)
          (let* ((rest (csky-trim (subseq tr 7)))
                 (sp (position-if #'csky-ws-p rest)))
            (when sp
              (let ((name (subseq rest 0 sp))
                    (val (csky-trim (subseq rest sp))))
                (when (search "_ISA_" name)
                  (let ((sh (search "<<" val)))
                    (when sh
                      (let* ((after (csky-trim (subseq val (+ sh 2))))
                             (end (position-if-not #'digit-char-p after))
                             (bit (parse-integer after :end end)))
                        (setf (gethash name ht) (ash 1 bit))))))))))))
    ht))

;;; ---- Parse OPRND_MASK_* from opcodes/csky-opc.h ----

(defun csky-parse-masks (clean-text)
  "Return hash table mapping mask suffix (e.g. \"0_4\", \"16_20or21_25\") to integer mask."
  (let ((ht (make-hash-table :test #'equal))
        (lines (split clean-text (string #\Newline))))
    (dolist (line lines)
      (let ((tr (csky-trim line)))
        (when (prefixp "#define" tr)
          (let* ((rest (csky-trim (subseq tr 7)))
                 (sp (position-if #'csky-ws-p rest)))
            (when sp
              (let ((name (subseq rest 0 sp))
                    (val (csky-trim (subseq rest sp))))
                (when (prefixp "OPRND_MASK_" name)
                  (let ((key (subseq name 11)))
                    (if (or (prefixp "0x" val) (prefixp "0X" val))
                        (setf (gethash key ht) (csky-parse-int val))
                        (let ((acc 0))
                          (dolist (part (split val "|"))
                            (let* ((tok (csky-trim part))
                                   (k (if (prefixp "OPRND_MASK_" tok) (subseq tok 11) tok))
                                   (v (gethash k ht)))
                              (unless v (die "unknown OPRND_MASK_~A in ~A" k name))
                              (setq acc (logior acc v))))
                          (setf (gethash key ht) acc)))))))))))
    ht))

;;; ---- Parse opcode table entries ----

(defstruct csky-raw
  abi      ; 1 or 2
  mnem     ; string
  width    ; 16 or 32
  opcode   ; integer
  oprnds   ; list of (mask-key type-name shift-int)
  isa      ; integer bitmask
  work     ; string or nil
  fmask    ; fixed bits mask
  match)   ; (logand opcode fmask)

(defun csky-eval-isa (expr isa-ht)
  (let ((acc 0)
        (cleaned (substitute #\Space #\( (substitute #\Space #\) expr))))
    (dolist (part (split cleaned "|"))
      (let ((tok (csky-trim part)))
        (unless (or (= (length tok) 0) (string= tok "0"))
          (let ((v (gethash tok isa-ht)))
            (unless v (die "unknown C-SKY ISA flag ~S" tok))
            (setq acc (logior acc v))))))
    acc))

(defun csky-shift-value (s)
  (let ((s (csky-trim s)))
    (cond
      ((string= s "OPRND_SHIFT_0_BIT") 0)
      ((string= s "OPRND_SHIFT_1_BIT") 1)
      ((string= s "OPRND_SHIFT_2_BIT") 2)
      ((string= s "OPRND_SHIFT_3_BIT") 3)
      ((string= s "OPRND_SHIFT_4_BIT") 4)
      (t (die "unknown shift ~S" s)))))

(defun csky-parse-oprnd (s)
  "Parse one operand specification into a list of (mask-key type-name shift)."
  (let ((s (csky-trim s)))
    (cond
      ((or (prefixp "BRACKET_OPRND" s) (prefixp "ABRACKET_OPRND" s))
       (let* ((lp (position #\( s))
              (rp (csky-find-matching-paren s lp))
              (args (csky-split-args (subseq s (1+ lp) rp))))
         (mapcan #'csky-parse-oprnd args)))
      ((prefixp "OPRND_SHIFT" s)
       (let* ((sh (- (char-code (char s 11)) (char-code #\0)))
              (lp (position #\( s))
              (rp (csky-find-matching-paren s lp))
              (args (csky-split-args (subseq s (1+ lp) rp))))
         (list (list (first args) (second args) sh))))
      ((and (> (length s) 0) (char= (char s 0) #\())
       (let* ((rp (csky-find-matching-paren s 0))
              (args (csky-split-args (subseq s 1 rp))))
         (list (list (first args) (second args) (csky-shift-value (third args))))))
      (t (die "unrecognized operand spec ~S" s)))))

(defun csky-parse-info (s)
  "Parse OPCODE_INFO* / SOPCODE_INFO* -> (values opcode oprnds)."
  (let* ((s (csky-trim s))
         (lp (or (position #\( s) (die "expected '(' in ~S" s)))
         (rp (csky-find-matching-paren s lp))
         (args (csky-split-args (subseq s (1+ lp) rp)))
         (op (csky-parse-int (first args)))
         (oprnds nil))
    (dolist (a (rest args))
      (setq oprnds (nconc oprnds (csky-parse-oprnd a))))
    (values op oprnds)))

(defparameter *csky-entry-macros*
  '("OP16" "OP16_WITH_WORK" "DOP16"
    "OP32" "OP32_WITH_WORK" "DOP32" "DOP32_WITH_WORK"
    "OP16_OP32" "OP16_OP32_WITH_WORK"
    "DOP16_OP32" "DOP16_OP32_WITH_WORK"
    "OP16_DOP32" "OP16_DOP32_WITH_WORK"
    "DOP16_DOP32" "DOP16_DOP32_WITH_WORK"))

(defun csky-parse-table (section abi isa-ht mask-ht)
  "Parse every OP*/DOP* entry in SECTION of csky-opc.h."
  (let ((n (length section)) (i 0) (out nil))
    (flet ((add-arm (mnem width info-str isa-str work)
             (multiple-value-bind (op oprnds) (csky-parse-info info-str)
               (let* ((full (if (= width 16) #xffff #xffffffff))
                      (omask 0))
                 (dolist (o oprnds)
                   (unless (string= (first o) "NONE")
                     (let ((m (gethash (first o) mask-ht)))
                       (unless m (die "unknown mask ~S in ~A" (first o) mnem))
                       (setq omask (logior omask m)))))
                 (let ((fmask (logandc2 full omask)))
                   (push (make-csky-raw :abi abi :mnem mnem :width width
                                        :opcode op :oprnds oprnds
                                        :isa (csky-eval-isa isa-str isa-ht)
                                        :work work :fmask fmask
                                        :match (logand op fmask))
                         out))))))
      (loop while (< i n) do
        (let ((c (char section i)))
          (cond
            ((char= c #\")
             (incf i)
             (loop while (and (< i n) (char/= (char section i) #\")) do
               (when (char= (char section i) #\\) (incf i))
               (incf i))
             (incf i))
            ((or (char= c #\O) (char= c #\D))
             (if (and (> i 0) (csky-ident-char-p (char section (1- i))))
                 (incf i)
                 (let ((j i))
                   (loop while (and (< j n) (csky-ident-char-p (char section j))) do (incf j))
                   (let ((tok (subseq section i j)))
                     (if (member tok *csky-entry-macros* :test #'string=)
                         (let ((k j))
                           (loop while (and (< k n) (csky-ws-p (char section k))) do (incf k))
                           (if (and (< k n) (char= (char section k) #\())
                               (let* ((rp (csky-find-matching-paren section k))
                                      (args (csky-split-args (subseq section (1+ k) rp)))
                                      (mnem (csky-unquote (first args)))
                                      (with-work (search "_WITH_WORK" tok))
                                      (work (when with-work (car (last args)))))
                                 (cond
                                   ((or (string= tok "OP16") (string= tok "OP16_WITH_WORK"))
                                    (add-arm mnem 16 (second args) (third args) work))
                                   ((string= tok "DOP16")
                                    (add-arm mnem 16 (second args) (fourth args) work)
                                    (add-arm mnem 16 (third args) (fourth args) work))
                                   ((or (string= tok "OP32") (string= tok "OP32_WITH_WORK"))
                                    (add-arm mnem 32 (second args) (third args) work))
                                   ((or (string= tok "DOP32") (string= tok "DOP32_WITH_WORK"))
                                    (add-arm mnem 32 (second args) (fourth args) work)
                                    (add-arm mnem 32 (third args) (fourth args) work))
                                   ((or (string= tok "OP16_OP32") (string= tok "OP16_OP32_WITH_WORK"))
                                    (add-arm mnem 16 (second args) (third args) work)
                                    (add-arm mnem 32 (fourth args) (fifth args) work))
                                   ((or (string= tok "DOP16_OP32") (string= tok "DOP16_OP32_WITH_WORK"))
                                    (add-arm mnem 16 (second args) (fourth args) work)
                                    (add-arm mnem 16 (third args) (fourth args) work)
                                    (add-arm mnem 32 (fifth args) (sixth args) work))
                                   ((or (string= tok "OP16_DOP32") (string= tok "OP16_DOP32_WITH_WORK"))
                                    (add-arm mnem 16 (second args) (third args) work)
                                    (add-arm mnem 32 (fourth args) (sixth args) work)
                                    (add-arm mnem 32 (fifth args) (sixth args) work))
                                   ((or (string= tok "DOP16_DOP32") (string= tok "DOP16_DOP32_WITH_WORK"))
                                    (add-arm mnem 16 (second args) (fourth args) work)
                                    (add-arm mnem 16 (third args) (fourth args) work)
                                    (add-arm mnem 32 (fifth args) (seventh args) work)
                                    (add-arm mnem 32 (sixth args) (seventh args) work))
                                   (t (die "unhandled macro ~A" tok)))
                                 (setq i (1+ rp)))
                               (setq i j)))
                         (setq i j))))))
            (t (incf i))))))
    (nreverse out)))

;;; ---- Filtering, deduplication and pattern formatting ----

(defparameter *csky-pseudo-works*
  '("v2_work_jbr" "v2_work_jbtf" "v2_work_jbsr" "v2_work_bgeni" "v2_work_rotlc" "v2_work_not"))

(defun csky-pseudo-p (e)
  (or (and (csky-raw-work e) (member (csky-raw-work e) *csky-pseudo-works* :test #'string=))
      (some (lambda (o) (or (string= (second o) "ELRW_CONSTANT")
                            (string= (second o) "IMM32b")))
            (csky-raw-oprnds e))
      (and (= (csky-raw-opcode e) 0) (not (string= (csky-raw-mnem e) "bkpt")))))

(defun csky-pattern-string (e mask-ht)
  "Build MSB-first definsn pattern string for C-SKY encoding E."
  (let* ((w (csky-raw-width e))
         (op (csky-raw-match e))
         (owners (make-array w :initial-element nil))
         (op-idx 0))
    ;; Assign each operand bit to the first operand claiming it.
    (dolist (o (csky-raw-oprnds e))
      (unless (string= (first o) "NONE")
        (let ((m (gethash (first o) mask-ht))
              (claimed nil))
          (loop for bit from (1- w) downto 0 do
            (when (and (logbitp bit m) (null (aref owners bit)))
              (setf (aref owners bit) op-idx
                    claimed t)))
          (when claimed (incf op-idx)))))
    ;; Collect contiguous runs MSB to LSB: (:fixed bits-str) or (:field idx width)
    (let ((runs nil) (bit (1- w)))
      (loop while (>= bit 0) do
        (let ((own (aref owners bit)))
          (if (null own)
              (let ((s (with-output-to-string (o)
                         (loop while (and (>= bit 0) (null (aref owners bit))) do
                           (write-char (if (logbitp bit op) #\1 #\0) o)
                           (decf bit)))))
                (push (list :fixed s) runs))
              (let ((cnt 0))
                (loop while (and (>= bit 0) (eql (aref owners bit) own)) do
                  (incf cnt) (decf bit))
                (push (list :field own cnt) runs)))))
      (setq runs (nreverse runs))
      ;; Count how many runs each operand index has (for o0 vs o0a/o0b naming)
      (let ((counts (make-array (max 1 op-idx) :initial-element 0))
            (seen (make-array (max 1 op-idx) :initial-element 0)))
        (dolist (r runs)
          (when (eq (first r) :field)
            (incf (aref counts (second r)))))
        (let ((parts nil))
          (dolist (r runs)
            (if (eq (first r) :fixed)
                (push (second r) parts)
                (let* ((idx (second r))
                       (cnt (third r))
                       (tot (aref counts idx))
                       (ord (aref seen idx)))
                  (incf (aref seen idx))
                  (push (if (= tot 1)
                            (format nil "o~D:~D" idx cnt)
                            (format nil "o~D~C:~D" idx (code-char (+ (char-code #\a) ord)) cnt))
                        parts))))
          (when (and (= (csky-raw-abi e) 2) (= w 16))
            (push "................" parts))
          (format nil "~{~A~^ ~}" (nreverse parts)))))))

(defun csky-syntax-string (e)
  (let ((ops (csky-raw-oprnds e)))
    (if (null ops)
        (csky-raw-mnem e)
        (format nil "~A ~{~A~^, ~}" (csky-raw-mnem e) (mapcar #'second ops)))))

(defun csky-parse-targets (spec isa-ht)
  "Parse NAME:ABI:FLAG,.../NAME:ABI:FLAG,... -> list of (model-kw abi isa-mask)."
  (let ((out nil))
    (dolist (part (split spec "/"))
      (let ((tr (csky-trim part)))
        (when (> (length tr) 0)
          (let* ((fields (split tr ":"))
                 (name (first fields))
                 (abi (parse-integer (second fields)))
                 (flags (split (third fields) ","))
                 (mask 0))
            (dolist (f flags)
              (let* ((ft (csky-trim f))
                     (v (gethash ft isa-ht)))
                (unless v (die "unknown target ISA flag ~S in ~S" ft spec))
                (setq mask (logior mask v))))
            (push (list (intern (string-upcase name) :keyword) abi mask name) out)))))
    (nreverse out)))

(defstruct csky-enc
  name     ; string
  abi      ; 1 or 2
  width    ; 16 or 32
  fmask
  match
  pattern
  syntax
  models   ; list of model keywords
  also)    ; list of alternate syntax strings

(defun csky-collect-encodings (v1-raw v2-raw targets mask-ht)
  "Filter, deduplicate across targets, drop same-mnemonic strict subsets, assign deterministic names."
  (let ((by-key (make-hash-table :test #'equal))
        (order nil))
    (flet ((process-abi (abi raw-list)
             (let ((abi-targets (remove-if-not (lambda (tg) (= (second tg) abi)) targets)))
               (dolist (e raw-list)
                 (unless (csky-pseudo-p e)
                   (let ((hit nil))
                     (dolist (tg abi-targets)
                       (when (/= (logand (csky-raw-isa e) (third tg)) 0)
                         (push (first tg) hit)))
                     (setq hit (nreverse hit))
                     (when hit
                       (let* ((key (list abi (csky-raw-width e) (csky-raw-fmask e) (csky-raw-match e)))
                              (cur (gethash key by-key))
                              (syn (csky-syntax-string e)))
                         (if cur
                             (progn
                               (dolist (m hit)
                                 (unless (member m (csky-enc-models cur))
                                   (setf (csky-enc-models cur) (append (csky-enc-models cur) (list m)))))
                               (unless (or (string= syn (csky-enc-syntax cur))
                                           (member syn (csky-enc-also cur) :test #'string=))
                                 (setf (csky-enc-also cur) (append (csky-enc-also cur) (list syn)))))
                             (let ((enc (make-csky-enc
                                         :name (csky-raw-mnem e)
                                         :abi abi
                                         :width (csky-raw-width e)
                                         :fmask (csky-raw-fmask e)
                                         :match (csky-raw-match e)
                                         :pattern (csky-pattern-string e mask-ht)
                                         :syntax syn
                                         :models hit
                                         :also nil)))
                               (setf (gethash key by-key) enc)
                               (push enc order)))))))))))
      (process-abi 1 v1-raw)
      (process-abi 2 v2-raw))
    (let* ((all (nreverse order))
           ;; Drop same-(abi, mnem, width) strict-subset shorthand arms from the models that have the wider arm
           ;; (a narrower form of an older model stays: FPUv2's 4-bit registers under FPUv3's 5-bit ones)
           (narrowed (mapcar
                      (lambda (e1)
                        (let ((e (copy-csky-enc e1)))
                          (dolist (e2 all e)
                            (when (and (not (eq e1 e2))
                                       (= (csky-enc-abi e1) (csky-enc-abi e2))
                                       (= (csky-enc-width e1) (csky-enc-width e2))
                                       (string= (csky-enc-name e1) (csky-enc-name e2))
                                       (/= (csky-enc-fmask e1) (csky-enc-fmask e2))
                                       (= (logand (csky-enc-fmask e1) (csky-enc-fmask e2)) (csky-enc-fmask e2))
                                       (= (logand (csky-enc-match e1) (csky-enc-fmask e2)) (csky-enc-match e2)))
                              (setf (csky-enc-models e)
                                    (remove-if (lambda (m) (member m (csky-enc-models e2))) (csky-enc-models e)))))))
                      all))
           (kept (remove-if (lambda (e) (null (csky-enc-models e))) narrowed))
           ;; Assign unique deterministic symbol names: v1.<mnem> or <mnem>.16 / <mnem>.32
           (used (make-hash-table :test #'equal)))
      (dolist (enc kept)
        (let* ((base (if (= (csky-enc-abi enc) 1)
                         (format nil "v1.~A" (csky-enc-name enc))
                         (format nil "~A.~D" (csky-enc-name enc) (csky-enc-width enc))))
               (cnt (1+ (gethash base used 0))))
          (setf (gethash base used) cnt)
          (setf (csky-enc-name enc)
                (if (= cnt 1) base (format nil "~A.~D" base cnt)))))
      kept)))

(defun csky-main ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (targets-spec (need-setting "targets"))
         (h-text (file-string (format nil "~A/include/opcode/csky.h" dir)))
         (opc-text (file-string (format nil "~A/opcodes/csky-opc.h" dir)))
         (isa-ht (csky-parse-isa-flags h-text))
         (clean (csky-strip-c opc-text))
         (mask-ht (csky-parse-masks clean))
         (v1-pos (or (search "csky_v1_opcodes[]" clean) (die "csky_v1_opcodes[] not found")))
         (v2-pos (or (search "csky_v2_opcodes[]" clean) (die "csky_v2_opcodes[] not found")))
         (v1-raw (csky-parse-table (subseq clean v1-pos v2-pos) 1 isa-ht mask-ht))
         (v2-raw (csky-parse-table (subseq clean v2-pos) 2 isa-ht mask-ht))
         (targets (csky-parse-targets targets-spec isa-ht))
         (encs (csky-collect-encodings v1-raw v2-raw targets mask-ht)))
    (emit-line ";;;; opcodes.lisp - C-SKY instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (csky.lisp) from GNU binutils ~A,~%" version)
    (emit-line ";;;; include/opcode/csky.h and opcodes/csky-opc.h (GPL-3.0-or-later) [BINUTILS],")
    (emit ";;;; for the targets ~{~A~^ ~}.~%" (mapcar #'fourth targets))
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target csky-regen")
    (emit-line ";;;; (src/isa/csky/README.md).")
    (emit-line "")
    (emit-line "(in-package :isa.csky)")
    (emit-line "")
    (dolist (enc encs)
      (emit "(defcskyenc ~A ~S :len ~D :in (~{:~A~^ ~})"
            (csky-enc-name enc)
            (csky-enc-pattern enc)
            (/ (csky-enc-width enc) 8)
            (mapcar (lambda (k) (string-downcase (symbol-name k))) (csky-enc-models enc)))
      (emit-line "")
      (emit "  :syntax ~S" (csky-enc-syntax enc))
      (when (csky-enc-also enc)
        (emit-line "")
        (emit "  :also (~{~S~^ ~})" (csky-enc-also enc)))
      (emit-line ")"))))

(csky-main)
