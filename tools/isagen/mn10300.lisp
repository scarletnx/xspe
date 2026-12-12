;;;; mn10300.lisp - GNU binutils' MN10300/AM33 opcode table as src/isa/mn10300/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (binutils source root), version (binutils release).
;;;; Reads include/opcode/mn10300.h and opcodes/m10300-opc.c and emits one
;;;; (defmnenc NAME "32-BIT-PATTERN" :op :OP :fmt :FMT :len N :mach :MACH :ops (...))
;;;; form per canonical instruction encoding (left-aligned in a 32-bit big-endian
;;;; fetch word).
;;;;
;;;; Canonicalization (deterministic, zero-overlap per model):
;;;;   - Generic UDF placeholder slots (udf00..udf15, udf20..udf35, udfu00..udfu15)
;;;;     are excluded: on AM30 specific UDF slots carry putx/getx/mulq/mulqu/sat16/
;;;;     sat24/bsch, and on AM33/AM33-2 the prefix space carries extended instructions.
;;;;   - Identical encodings present on both AM30 and AM33 (mov (sd8,am),sp and
;;;;     mov sp,(sd8,an)) are merged into :base so all models share one encoding.
;;;;   - Exact duplicate (opcode, mask) rows within a model (binutils synthetic
;;;;     swapped-operand 0xf7 aliases, repeated-register ext* aliases, and the
;;;;     reg-reg counterpart of the 4 dual 0x80/0x90/0xa0/0xb0 reg/imm8 opcodes)
;;;;     keep the first canonical row; the 4 dual reg/imm8 opcodes carry :dual t.
;;;;   - Strict-subset assembler shorthands with a fixed immediate byte (mov/movbu/
;;;;     movhu (sp) = disp 0, and 1-bit asr/lsr/asl = count 1) are dropped in favour
;;;;     of the general encoding covering all 256 immediate values.
;;;;
;;;; Output depends only on the input so a rerun writes identical bytes.

(in-package :isagen)

(defstruct (mn-opnd (:conc-name mno-))
  (name "" :type string)
  (bits 0 :type fixnum)
  (shift 0 :type fixnum)
  (flags 0 :type integer))

(defstruct (mn-row (:conc-name mnr-))
  (name "" :type string)
  (opc 0 :type integer)
  (mask 0 :type integer)
  (opc32 0 :type integer)
  (mask32 0 :type integer)
  (nomatch 0 :type integer)
  (fmt "" :type string)
  (len 0 :type fixnum)
  (mach :base)
  (dual nil)
  (ops nil))

(defun mn-starts-with (s pre)
  (and (>= (length s) (length pre))
       (string= s pre :end1 (length pre))))

(defun mn-split-lines (s)
  (let ((out nil) (start 0) (n (length s)))
    (loop for i from 0 below n do
      (when (char= (char s i) #\Newline)
        (push (subseq s start i) out)
        (setq start (1+ i))))
    (when (< start n)
      (push (subseq s start) out))
    (nreverse out)))

(defun mn-strip-comments (s)
  "strip /* ... */ and // ... comments from C source"
  (with-output-to-string (out)
    (let ((n (length s))
          (i 0)
          (in-str nil))
      (loop while (< i n) do
        (let ((c (char s i)))
          (cond
            (in-str
             (write-char c out)
             (when (and (char= c #\\) (< (1+ i) n))
               (incf i)
               (write-char (char s i) out))
             (when (char= c #\") (setq in-str nil))
             (incf i))
            ((char= c #\")
             (setq in-str t)
             (write-char c out)
             (incf i))
            ((and (char= c #\/) (< (1+ i) n) (char= (char s (1+ i)) #\*))
             (incf i 2)
             (loop while (and (< (1+ i) n)
                              (not (and (char= (char s i) #\*)
                                        (char= (char s (1+ i)) #\/))))
                   do (when (char= (char s i) #\Newline) (write-char #\Newline out))
                      (incf i))
             (incf i 2))
            ((and (char= c #\/) (< (1+ i) n) (char= (char s (1+ i)) #\/))
             (loop while (and (< i n) (not (char= (char s i) #\Newline))) do (incf i)))
            (t
             (write-char c out)
             (incf i))))))))

(defun mn-parse-defines (path)
  "parse #define NAME VALUE constants from mn10300.h -> hash table string->integer"
  (let ((tab (make-hash-table :test 'equal))
        (text (mn-strip-comments (file-string path))))
    (dolist (raw (mn-split-lines text))
      (let ((s (trim raw)))
        (when (mn-starts-with s "#define")
          (let* ((rest (trim (subseq s 7)))
                 (sp (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) rest)))
            (when sp
              (let* ((name (subseq rest 0 sp))
                     (val (trim (subseq rest sp))))
                (when (and (plusp (length val))
                           (not (position #\( name))
                           (or (digit-char-p (char val 0))
                               (mn-starts-with val "0x")
                               (mn-starts-with val "0X")))
                  (let ((v (ignore-errors (c-integer val path))))
                    (when v (setf (gethash name tab) v))))))))))
    tab))

(defun mn-eval-flags (expr defs ctx)
  "evaluate bitwise-OR flag expression like MN10300_OPERAND_A | MN10300_OPERAND_B"
  (let ((s (trim expr)))
    (if (or (zerop (length s)) (string= s "0"))
        0
        (let ((acc 0))
          (dolist (part (split s "|"))
            (let* ((tok (trim part))
                   (v (gethash tok defs)))
              (cond
                (v (setq acc (logior acc v)))
                ((plusp (length tok))
                 (setq acc (logior acc (c-integer tok ctx)))))))
          acc))))

(defun mn-parse-signed-int (s ctx)
  (let ((s (trim s)))
    (if (and (plusp (length s)) (char= (char s 0) #\-))
        (- (c-integer (subseq s 1) ctx))
        (c-integer s ctx))))

(defun mn-parse-operands (text defs ctx)
  "parse mn10300_operands[] from m10300-opc.c -> hash table name->mn-opnd"
  (let ((tab (make-hash-table :test 'equal))
        (start (search "mn10300_operands[]" text))
        (end (search "mn10300_opcodes[]" text)))
    (unless (and start end (< start end))
      (die "~A: cannot locate mn10300_operands[]" ctx))
    (let ((sec (subseq text start end))
          (cur-name nil))
      (dolist (raw (mn-split-lines sec))
        (let ((s (trim raw)))
          (cond
            ((mn-starts-with s "#define")
             (let* ((rest (trim (subseq s 7)))
                    (sp (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab) (char= c #\())) rest)))
               (when (and sp (not (char= (char rest sp) #\()))
                 (setq cur-name (subseq rest 0 sp)))))
            ((and cur-name (mn-starts-with s "{"))
             (let ((close (position #\} s)))
               (when close
                 (let ((parts (split (subseq s 1 close) ",")))
                   (unless (= (length parts) 3)
                     (die "~A: bad operand init for ~A: ~A" ctx cur-name s))
                   (setf (gethash cur-name tab)
                         (make-mn-opnd
                          :name cur-name
                          :bits (mn-parse-signed-int (first parts) ctx)
                          :shift (mn-parse-signed-int (second parts) ctx)
                          :flags (mn-eval-flags (third parts) defs ctx)))
                   (setq cur-name nil)))))))))
    tab))

(defun mn-split-top-commas (s)
  "split S on commas outside parentheses"
  (let ((out nil) (start 0) (depth 0) (n (length s)))
    (dotimes (i n)
      (let ((c (char s i)))
        (cond
          ((char= c #\() (incf depth))
          ((char= c #\)) (decf depth))
          ((and (char= c #\,) (zerop depth))
           (let ((tok (trim (subseq s start i))))
             (when (plusp (length tok)) (push tok out)))
           (setq start (1+ i))))))
    (let ((tail (trim (subseq s start))))
      (when (plusp (length tail)) (push tail out)))
    (nreverse out)))

(defun mn-parse-op-list (raw-ops)
  "parse C operand initializer list (expanding MEM/MEM2/MEMINC/MEMINC2 and PAREN...PAREN)"
  (let ((items (mn-split-top-commas raw-ops))
        (out nil)
        (i 0))
    (loop while (< i (length items)) do
      (let* ((it (nth i items))
             (lp (position #\( it)))
        (cond
          ((string= it "UNUSED") (incf i))
          ((string= it "PAREN")
           ;; explicit PAREN, X, PAREN (e.g. jmp/calls (an))
           (let ((inner nil))
             (incf i)
             (loop while (and (< i (length items)) (not (string= (nth i items) "PAREN"))) do
               (push (nth i items) inner)
               (incf i))
             (when (< i (length items)) (incf i))
             (setq inner (nreverse inner))
             (if (= (length inner) 1)
                 (push (list :mem (first inner)) out)
                 (push (cons :mem2 inner) out))))
          (lp
           (let* ((macro (trim (subseq it 0 lp)))
                  (rp (position #\) it :from-end t))
                  (args (mn-split-top-commas (subseq it (1+ lp) rp))))
             (cond
               ((string= macro "MEM") (push (list :mem (first args)) out))
               ((string= macro "MEM2") (push (list :mem2 (first args) (second args)) out))
               ((string= macro "MEMINC") (push (list :meminc (first args)) out))
               ((string= macro "MEMINC2") (push (list :meminc2 (first args) (second args)) out))
               (t (die "mn10300: unknown operand macro ~A" it))))
           (incf i))
          (t
           (push it out)
           (incf i)))))
    (nreverse out)))

(defun mn-fmt-size (fmt)
  (cond
    ((string= fmt "FMT_S0") 1)
    ((or (string= fmt "FMT_S1") (string= fmt "FMT_D0")) 2)
    ((or (string= fmt "FMT_S2") (string= fmt "FMT_D1") (string= fmt "FMT_D6")) 3)
    ((or (string= fmt "FMT_D2") (string= fmt "FMT_D7") (string= fmt "FMT_D10")) 4)
    ((or (string= fmt "FMT_S4") (string= fmt "FMT_D3")) 5)
    ((or (string= fmt "FMT_D4") (string= fmt "FMT_D8")) 6)
    ((or (string= fmt "FMT_S6") (string= fmt "FMT_D5") (string= fmt "FMT_D9")) 7)
    (t (die "mn10300: unknown format ~A" fmt))))

(defun mn-word-shift (len)
  (case len
    (1 24)
    (2 16)
    (3 8)
    (t 0)))

(defun mn-extra-shift (fmt)
  (cond
    ((or (string= fmt "FMT_S1") (string= fmt "FMT_D1")
         (string= fmt "FMT_D7") (string= fmt "FMT_D8") (string= fmt "FMT_D9"))
     8)
    ((or (string= fmt "FMT_S2") (string= fmt "FMT_S4") (string= fmt "FMT_S6")
         (string= fmt "FMT_D2") (string= fmt "FMT_D4") (string= fmt "FMT_D5"))
     16)
    (t 0)))

(defun mn-mach-kw (s)
  (cond
    ((string= s "0") :base)
    ((string= s "AM30") :am30)
    ((string= s "AM33") :am33)
    ((string= s "AM33_2") :am33-2)
    (t (die "mn10300: unknown machine ~A" s))))

(defun mn-parse-opcodes (text ctx)
  "parse mn10300_opcodes[] -> list of mn-row"
  (let ((start (search "mn10300_opcodes[]" text))
        (rows nil))
    (unless start (die "~A: cannot locate mn10300_opcodes[]" ctx))
    (let* ((sec (subseq text start))
           (n (length sec))
           (i (position #\{ sec)))
      (incf i) ; past opening { of array
      (loop while (< i n) do
        (let ((open (position #\{ sec :start i)))
          (unless open (return))
          ;; match balanced braces for one struct initializer
          (let ((depth 0) (j open) (in-str nil))
            (loop while (< j n) do
              (let ((c (char sec j)))
                (cond
                  (in-str
                   (when (char= c #\") (setq in-str nil)))
                  ((char= c #\") (setq in-str t))
                  ((char= c #\{) (incf depth))
                  ((char= c #\})
                   (decf depth)
                   (when (zerop depth) (return)))))
              (incf j))
            (when (>= j n) (return))
            (let* ((entry (trim (subseq sec (1+ open) j)))
                   (q1 (position #\" entry)))
              (setq i (1+ j))
              (when q1
                (let* ((q2 (position #\" entry :start (1+ q1)))
                       (name (subseq entry (1+ q1) q2))
                       (rest (trim (subseq entry (1+ q2))))
                       (brace-open (position #\{ rest))
                       (brace-close (position #\} rest :from-end t))
                       (head (trim (subseq rest 0 brace-open)))
                       (ops-str (trim (subseq rest (1+ brace-open) brace-close)))
                       (cols (remove-if (lambda (x) (zerop (length x)))
                                        (mapcar #'trim (split head ",")))))
                  (unless (= (length cols) 5)
                    (die "~A: expected 5 fields after ~A, got ~S" ctx name cols))
                  (let* ((opc (c-integer (first cols) ctx))
                         (mask (c-integer (second cols) ctx))
                         (nom (c-integer (third cols) ctx))
                         (fmt (fourth cols))
                         (mach (mn-mach-kw (fifth cols)))
                         (len (mn-fmt-size fmt))
                         (wsh (mn-word-shift len)))
                    (push (make-mn-row
                           :name name
                           :opc opc
                           :mask mask
                           :opc32 (ash opc wsh)
                           :mask32 (ash mask wsh)
                           :nomatch nom
                           :fmt fmt
                           :len len
                           :mach mach
                           :ops (mn-parse-op-list ops-str))
                          rows)))))))))
    (nreverse rows)))

(defun mn-describe-atom (tok row opnds defs)
  "convert one operand token into a structured descriptor for defmn.lisp"
  (let ((o (gethash tok opnds)))
    (unless o (die "mn10300: unknown operand token ~A in ~A" tok (mnr-name row)))
    (let* ((bits (mno-bits o))
           (shift (mno-shift o))
           (flags (mno-flags o))
           (fmt (mnr-fmt row))
           (len (mnr-len row))
           (wsh (mn-word-shift len))
           (esh (mn-extra-shift fmt))
           (f-dreg (gethash "MN10300_OPERAND_DREG" defs))
           (f-areg (gethash "MN10300_OPERAND_AREG" defs))
           (f-rreg (gethash "MN10300_OPERAND_RREG" defs))
           (f-xrreg (gethash "MN10300_OPERAND_XRREG" defs))
           (f-fsreg (gethash "MN10300_OPERAND_FSREG" defs))
           (f-fdreg (gethash "MN10300_OPERAND_FDREG" defs))
           (f-signed (gethash "MN10300_OPERAND_SIGNED" defs))
           (f-split (gethash "MN10300_OPERAND_SPLIT" defs))
           (f-24 (gethash "MN10300_OPERAND_24BIT" defs))
           (f-ext (gethash "MN10300_OPERAND_EXTENDED" defs))
           (f-regs (gethash "MN10300_OPERAND_REG_LIST" defs))
           (f-pcrel (gethash "MN10300_OPERAND_PCREL" defs))
           (f-sp (gethash "MN10300_OPERAND_SP" defs))
           (f-usp (gethash "MN10300_OPERAND_USP" defs))
           (f-ssp (gethash "MN10300_OPERAND_SSP" defs))
           (f-msp (gethash "MN10300_OPERAND_MSP" defs))
           (f-pc (gethash "MN10300_OPERAND_PC" defs))
           (f-psw (gethash "MN10300_OPERAND_PSW" defs))
           (f-epsw (gethash "MN10300_OPERAND_EPSW" defs))
           (f-mdr (gethash "MN10300_OPERAND_MDR" defs))
           (f-fpcr (gethash "MN10300_OPERAND_FPCR" defs)))
      (cond
        ((not (zerop (logand flags f-sp))) '(:sp))
        ((not (zerop (logand flags f-usp))) '(:usp))
        ((not (zerop (logand flags f-ssp))) '(:ssp))
        ((not (zerop (logand flags f-msp))) '(:msp))
        ((not (zerop (logand flags f-pc))) '(:pc))
        ((not (zerop (logand flags f-psw))) '(:psw))
        ((not (zerop (logand flags f-epsw))) '(:epsw))
        ((not (zerop (logand flags f-mdr))) '(:mdr))
        ((not (zerop (logand flags f-fpcr))) '(:fpcr))
        ((not (zerop (logand flags f-dreg)))
         (list :dreg (+ shift esh wsh)))
        ((not (zerop (logand flags f-areg)))
         (list :areg (+ shift esh wsh)))
        ((not (zerop (logand flags f-rreg)))
         (list :rreg (+ shift esh wsh)))
        ((not (zerop (logand flags f-xrreg)))
         (list :xrreg (+ shift esh wsh)))
        ((not (zerop (logand flags (logior f-fsreg f-fdreg))))
         (let ((kind (if (not (zerop (logand flags f-fdreg))) :fdreg :fsreg)))
           (cond
             ((= bits 3)
              (list :fsacc 16 0))
             ((>= shift 0)
              (let ((lo (+ shift wsh))
                    (hi (+ 8 (logand 8 shift) (floor (logand shift 4) 4) wsh)))
                (list kind lo hi)))
             (t
              (let* ((lo (- shift))
                     (hi (floor lo 4)))
                (list kind (+ lo wsh) (+ hi wsh)))))))
        ((not (zerop (logand flags f-regs)))
         (cond
           ((not (zerop (logand flags f-ext)))
            ;; FMT_S6 call 0xdd: byte 5
            '(:regs-mem 5))
           (t
            ;; FMT_S1 movm (b1 -> pos 16), FMT_D1 movm (b2 -> pos 8),
            ;; FMT_S2 ret/retf (REGS_SHIFT8 -> b1 -> pos 16),
            ;; FMT_S4 call 0xcd (REGS -> b3 -> pos 0)
            (list :regs (+ shift wsh)))))
        ((not (zerop (logand flags f-split)))
         ;; 32-bit LE immediate/disp in memory
         (let ((off (cond
                      ((or (string= fmt "FMT_S4") (string= fmt "FMT_S6")) 1)
                      ((or (string= fmt "FMT_D4") (string= fmt "FMT_D5")) 2)
                      ((string= fmt "FMT_D9") 3)
                      (t (die "mn10300: unexpected split format ~A" fmt)))))
           (list (if (not (zerop (logand flags f-pcrel))) :pcrel32 :imm32) off)))
        ((not (zerop (logand flags f-24)))
         ;; FMT_D8: 24-bit LE at pc+3
         (list (if (not (zerop (logand flags f-signed))) :simm24 :imm24) 3))
        ((not (zerop (logand flags f-ext)))
         ;; 8-bit extended byte at end of instruction:
         ;; FMT_S4 (5B) -> off 4, FMT_D3 (5B) -> off 4, FMT_S6 (7B) -> off 6, FMT_D5 (7B) -> off 6
         (list :imm8-mem (1- len)))
        ((= bits 16)
         ;; 16-bit LE in memory
         (let ((off (cond
                      ((or (string= fmt "FMT_S2") (string= fmt "FMT_S4")) 1)
                      ((or (string= fmt "FMT_D2") (string= fmt "FMT_D3")) 2)
                      (t (die "mn10300: unexpected 16-bit imm format ~A" fmt))))
               (signed (not (zerop (logand flags f-signed))))
               (pcrel (not (zerop (logand flags f-pcrel)))))
           (list (cond (pcrel :pcrel16) (signed :simm16) (t :imm16)) off)))
        ((= bits 8)
         ;; 8-bit field inside the 32-bit fetch word
         (let ((pos (+ shift wsh))
               (signed (not (zerop (logand flags f-signed))))
               (pcrel (not (zerop (logand flags f-pcrel)))))
           (list (cond (pcrel :pcrel8) (signed :simm8) (t :imm8)) pos)))
        ((= bits 4)
         (let ((pos (+ shift wsh))
               (signed (not (zerop (logand flags f-signed)))))
           (list (if signed :simm4 :imm4) pos)))
        (t (die "mn10300: unhandled operand ~A (bits=~D shift=~D flags=#x~X)"
                tok bits shift flags))))))

(defun mn-describe-op (op row opnds defs)
  (if (consp op)
      (cons (first op) (mapcar (lambda (x) (mn-describe-atom x row opnds defs)) (rest op)))
      (mn-describe-atom op row opnds defs)))

(defun mn-pattern-string (opc32 mask32)
  "format 32-bit opcode/mask as MSB-first 32-char pattern string with byte spaces"
  (with-output-to-string (out)
    (loop for bit from 31 downto 0 do
      (when (and (< bit 31) (zerop (mod (1+ bit) 8)))
        (write-char #\Space out))
      (write-char
       (if (logbitp bit mask32)
           (if (logbitp bit opc32) #\1 #\0)
           #\-)
       out))))

(defun mn-mach-compatible-p (a b)
  "true if mach A and mach B can coexist in the same model"
  (not (or (and (eq a :am30) (member b '(:am33 :am33-2)))
           (and (eq b :am30) (member a '(:am33 :am33-2))))))

(defun mn-canonicalize (rows)
  "canonicalize parsed binutils rows -> deterministic, zero-overlap-per-model list"
  ;; 1. Drop generic udf* placeholders
  (let ((non-udf (remove-if (lambda (r) (mn-starts-with (mnr-name r) "udf")) rows)))
    ;; 2. Merge exact same (opc32, mask32) that appears on both AM30 and AM33 into :base
    (let ((am30-keys (make-hash-table :test 'equal))
          (am33-keys (make-hash-table :test 'equal)))
      (dolist (r non-udf)
        (let ((k (cons (mnr-opc32 r) (mnr-mask32 r))))
          (when (eq (mnr-mach r) :am30) (setf (gethash k am30-keys) t))
          (when (eq (mnr-mach r) :am33) (setf (gethash k am33-keys) t))))
      (dolist (r non-udf)
        (let ((k (cons (mnr-opc32 r) (mnr-mask32 r))))
          (when (and (gethash k am30-keys) (gethash k am33-keys))
            (setf (mnr-mach r) :base)))))
    ;; 3. Dedupe exact (opc32, mask32) keeping first row per compatible machine class;
    ;;    mark the 4 dual reg/imm8 opcodes (0x80/0x90/0xa0/0xb0) with :dual t.
    (let ((uniq nil))
      (dolist (r non-udf)
        (let ((prev (find-if (lambda (u)
                               (and (= (mnr-opc32 u) (mnr-opc32 r))
                                    (= (mnr-mask32 u) (mnr-mask32 r))
                                    (mn-mach-compatible-p (mnr-mach u) (mnr-mach r))))
                             uniq)))
          (if prev
              (when (and (string= (mnr-fmt prev) "FMT_S1")
                         (string= (mnr-fmt r) "FMT_S0")
                         (= (mnr-nomatch r) 3))
                (setf (mnr-dual prev) t))
              (push r uniq))))
      (setq uniq (nreverse uniq))
      ;; 4. Drop strict-specialization assembler aliases (same name, same fmt, compatible mach,
      ;;    strictly tighter mask than another row whose fixed bits agree)
      (let ((canon nil))
        (dolist (a uniq)
          (let ((is-spec
                  (some (lambda (b)
                          (and (not (eq a b))
                               (string= (mnr-name a) (mnr-name b))
                               (string= (mnr-fmt a) (mnr-fmt b))
                               (mn-mach-compatible-p (mnr-mach a) (mnr-mach b))
                               (= (logand (mnr-mask32 a) (mnr-mask32 b)) (mnr-mask32 b))
                               (/= (mnr-mask32 a) (mnr-mask32 b))
                               (= (logand (mnr-opc32 a) (mnr-mask32 b)) (mnr-opc32 b))))
                        uniq)))
            (unless is-spec (push a canon))))
        (setq canon (nreverse canon))
        ;; 5. Self-check: verify zero bit-pattern overlaps within every model!
        (dolist (model '((:am30 :base :am30)
                         (:am33 :base :am33)
                         (:am33-2 :base :am33 :am33-2)))
          (let ((sub (remove-if-not (lambda (r) (member (mnr-mach r) (rest model))) canon)))
            (loop for tail on sub
                  for a = (first tail) do
                    (dolist (b (rest tail))
                      (let ((common (logand (mnr-mask32 a) (mnr-mask32 b))))
                        (when (= (logand (mnr-opc32 a) common)
                                 (logand (mnr-opc32 b) common))
                          (die "mn10300: overlap in ~A: ~A (#x~8,'0X/#x~8,'0X) vs ~A (#x~8,'0X/#x~8,'0X)"
                               (first model)
                               (mnr-name a) (mnr-opc32 a) (mnr-mask32 a)
                               (mnr-name b) (mnr-opc32 b) (mnr-mask32 b))))))))
        canon))))

(defun mn-fmt-kw (fmt)
  (intern (substitute #\- #\_ (string-upcase fmt)) :keyword))

(defun mn-op-kw (name)
  (intern (string-upcase name) :keyword))

(defun mn-format-sexp (x)
  "render lowercase readable Lisp datum for generated file"
  (cond
    ((null x) "nil")
    ((eq x t) "t")
    ((keywordp x) (format nil ":~A" (string-downcase (symbol-name x))))
    ((symbolp x) (string-downcase (symbol-name x)))
    ((integerp x) (format nil "~D" x))
    ((consp x) (format nil "(~{~A~^ ~})" (mapcar #'mn-format-sexp x)))
    (t (format nil "~S" x))))

(defun mn10300 ()
  (let* ((dir (setting "dir"))
         (ver (or (setting "version") "unknown"))
         (hdr-path (format nil "~A/include/opcode/mn10300.h" dir))
         (opc-path (format nil "~A/opcodes/m10300-opc.c" dir))
         (defs (mn-parse-defines hdr-path))
         (opc-text (mn-strip-comments (file-string opc-path)))
         (opnds (mn-parse-operands opc-text defs opc-path))
         (rows (mn-canonicalize (mn-parse-opcodes opc-text opc-path)))
         (counts (make-hash-table :test 'equal))
         (idx (make-hash-table :test 'equal)))
    (dolist (r rows)
      (incf (gethash (mnr-name r) counts 0)))
    (emit ";;;; opcodes.lisp - Matsushita/Panasonic MN10300/AM33 instruction encodings (generated, do not edit).~%")
    (emit ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%")
    (emit ";;;;~%")
    (emit ";;;; GENERATED by tools/isagen (mn10300.lisp) from GNU binutils ~A~%" ver)
    (emit ";;;; include/opcode/mn10300.h and opcodes/m10300-opc.c (GPL-3.0-or-later).~%")
    (emit ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target mn10300-regen~%")
    (emit ";;;; (src/isa/mn10300/README.md).~%")
    (emit "~%")
    (emit "(in-package :isa.mn10300)~%")
    (emit "~%")
    (dolist (r rows)
      (let* ((base (mnr-name r))
             (n (gethash base counts))
             (k (gethash base idx 0))
             (sym (if (> n 1) (format nil "~A.~D" base k) base))
             (pat (mn-pattern-string (mnr-opc32 r) (mnr-mask32 r)))
             (desc-ops (mapcar (lambda (op) (mn-describe-op op r opnds defs)) (mnr-ops r))))
        (setf (gethash base idx) (1+ k))
        (emit "(defmnenc ~A ~S :op :~A :fmt ~A :len ~D :mach ~A~:[~; :dual t~] :ops ~A)~%"
              sym pat base
              (mn-format-sexp (mn-fmt-kw (mnr-fmt r)))
              (mnr-len r)
              (mn-format-sexp (mnr-mach r))
              (mnr-dual r)
              (mn-format-sexp desc-ops))))))

(mn10300)
