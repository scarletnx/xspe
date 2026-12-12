;;;; s390.lisp - the S/390 and z/Architecture opcode table of GNU binutils as src/isa/s390/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (a binutils source tree, GPL-3.0-or-later), version (its version).
;;;; It reads opcodes/s390-opc.c (s390_operands[], INSTR_* and MASK_* format macros) and opcodes/s390-opc.txt
;;;; (the opcode list), and writes one
;;;;
;;;;   (defs390enc ar "00011010 r1:4 r2:4" :len 2 :fmt :rr-rr :cpu :g5 :modes (:esa :zarch)
;;;;     :doc "add")
;;;;
;;;; per canonical encoding. The encoding is the 16-, 32- or 48-bit instruction word MSB first, in the notation
;;;; of definsn (src/core/isa.lisp): runs of 0/1 for the fixed mask bits, name:width for an operand field, '.'
;;;; for a reserved or unused bit.
;;;;
;;;; Extended mnemonics with fixed mask/condition nibbles (such as br/nopr in bcr, b/nop in bc, vab in va,
;;;; risbgz in risbg) are collapsed into the canonical base encoding whose mask strictly subsumes theirs, and
;;;; listed in :also. Template lines with '*' or '$' (conditional branch suffixes expanded by s390-mkopc) are
;;;; skipped because their base instructions (bc, bcr, brc, brcl, crb, etc.) already decode all condition masks.
;;;;
;;;; Field names (MSB-0 bit offsets from s390_operands[] in opcodes/s390-opc.c):
;;;;   r1 r2 r3 r4    register fields (GPR, FPR, AR, CR, VR, or register pairs)
;;;;   x2             index register (X_12, VX_12)
;;;;   b1 b2          base registers (B_16, B_32)
;;;;   d1 d2          12-bit unsigned displacements (D_20, D_36)
;;;;   dl dh          20-bit signed long displacement (D20_20: 12-bit low part at bit 20, 8-bit high part at 32)
;;;;   l l1 l2        length fields (L8_8, L4_8, L4_12)
;;;;   i2 i3 i4 i5    signed or unsigned immediate fields
;;;;   u12 u16        12-bit / 16-bit unsigned immediates (U12_16, U16_20)
;;;;   ri ri12 ri24   PC-relative signed halfword offsets (J16_*, J32_16, J12_12, J24_24)
;;;;   m1..m8         4-bit mask/unsigned fields at bit offsets 8, 12, 16, 20, 24, 28, 32, 36
;;;;   rxb            4-bit vector register-extension bits at bit offset 36 (on vector formats)
;;;;
;;;; An overlap between two canonical encodings of the same length, a duplicate canonical mnemonic, or an
;;;; unknown operand is an error. The output depends only on binutils' tables, so a rerun writes identical bytes.

(in-package :isagen)

;;; ---- parsing opcodes/s390-opc.c -------------------------------------------

(defun s390-strip-comments (text)
  "TEXT with /* ... */ and // ... comments replaced by spaces (newlines kept)."
  (let ((n (length text)))
    (with-output-to-string (o)
      (let ((i 0))
        (loop while (< i n)
              do (let ((c (char text i)))
                   (cond ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\*))
                          (let ((e (or (search "*/" text :start2 (+ i 2)) (die "open comment in s390-opc.c"))))
                            (write-char #\Space o)
                            (loop for k from i below e
                                  do (when (char= (char text k) #\Newline) (write-char #\Newline o)))
                            (setq i (+ e 2))))
                         ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\/))
                          (setq i (or (position #\Newline text :start i) n)))
                         (t (write-char c o) (incf i)))))))))

(defun s390-parse-opc-c (path)
  "Read opcodes/s390-opc.c -> (values operands instrs masks):
   operands: hash NAME -> (bits shift)
   instrs:   hash FMT  -> (len . operand-names)
   masks:    hash FMT  -> list of 6 byte values"
  (let* ((clean (s390-strip-comments (file-string path)))
         (lines (coerce (split clean (string #\Newline) :keep-empty t) 'simple-vector))
         (n (length lines))
         (operands (make-hash-table :test #'equal))
         (instrs (make-hash-table :test #'equal))
         (aliases nil)
         (masks (make-hash-table :test #'equal)))
    (dotimes (i n)
      (let ((l (trim (aref lines i))))
        (cond
          ;; #define MASK_<FMT> { 0xff, ... }
          ((prefixp "#define MASK_" l)
           (let* ((rest (trim (subseq l 13)))
                  (sp (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) rest))
                  (fmt (and sp (subseq rest 0 sp)))
                  (lb (and sp (position #\{ rest :start sp)))
                  (rb (and lb (position #\} rest :start lb))))
             (unless (and fmt lb rb) (die "s390: bad MASK_ line: ~A" l))
             (let ((bytes (mapcar (lambda (x) (c-integer (trim x) "mask byte"))
                                  (split (subseq rest (1+ lb) rb) ","))))
               (unless (= (length bytes) 6) (die "s390: MASK_~A has ~D bytes" fmt (length bytes)))
               (setf (gethash fmt masks) bytes))))
          ;; #define INSTR_<FMT> len, { op1, ... } OR #define INSTR_<FMT> INSTR_<OTHER>
          ((prefixp "#define INSTR_" l)
           (let* ((rest (trim (subseq l 14)))
                  (sp (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) rest))
                  (fmt (and sp (subseq rest 0 sp)))
                  (rhs (and sp (trim (subseq rest sp)))))
             (unless (and fmt rhs (plusp (length rhs))) (die "s390: bad INSTR_ line: ~A" l))
             (if (prefixp "INSTR_" rhs)
                 (let* ((e (or (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) rhs) (length rhs)))
                        (target (subseq rhs 6 e)))
                   (push (cons fmt target) aliases))
                 (let* ((comma (position #\, rhs))
                        (lb (and comma (position #\{ rhs :start comma)))
                        (rb (and lb (position #\} rhs :start lb))))
                   (unless (and comma lb rb) (die "s390: bad INSTR_~A: ~A" fmt l))
                   (let* ((len (c-integer (trim (subseq rhs 0 comma)) "insn length"))
                          (ops (remove-if (lambda (x) (or (zerop (length x)) (string= x "0")))
                                          (mapcar #'trim (split (subseq rhs (1+ lb) rb) ",")))))
                     (setf (gethash fmt instrs) (cons len ops)))))))
          ;; Operand definition in s390_operands[]: #define NAME (...), next line { bits, shift, flags }
          ((and (prefixp "#define " l) (< (1+ i) n))
           (let* ((rest (trim (subseq l 8)))
                  (sp (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) rest))
                  (name (and sp (subseq rest 0 sp)))
                  (nxt (trim (aref lines (1+ i)))))
             (when (and name (prefixp "{" nxt))
               (let ((rb (position #\} nxt)))
                 (when rb
                   (let ((parts (mapcar #'trim (split (subseq nxt 1 rb) ","))))
                     (when (>= (length parts) 2)
                       (let ((bits (c-integer (first parts) "operand bits"))
                             (shift (c-integer (second parts) "operand shift")))
                         (setf (gethash name operands) (list bits shift)))))))))))))
    (dolist (a (nreverse aliases))
      (let ((v (gethash (cdr a) instrs)))
        (unless v (die "s390: unknown INSTR_ alias target ~A" (cdr a)))
        (setf (gethash (car a) instrs) v)))
    (values operands instrs masks)))

;;; ---- field names -----------------------------------------------------------

(defparameter *s390-field-names*
  '(("R_8" . "r1") ("RE_8" . "r1") ("F_8" . "r1") ("FE_8" . "r1") ("A_8" . "r1") ("C_8" . "r1") ("V_8" . "r1")
    ("R_12" . "r2") ("RE_12" . "r2") ("F_12" . "r2") ("FE_12" . "r2") ("A_12" . "r2") ("C_12" . "r2") ("V_12" . "r2")
    ("R_16" . "r3") ("F_16" . "r3") ("FE_16" . "r3") ("V_16" . "r3")
    ("R_24" . "r1") ("RE_24" . "r1") ("F_24" . "r1") ("FE_24" . "r1") ("A_24" . "r1")
    ("R_28" . "r2") ("RE_28" . "r2") ("F_28" . "r2") ("FE_28" . "r2") ("A_28" . "r2")
    ("R_32" . "r4") ("F_32" . "r4") ("FE_32" . "r4") ("V_32" . "r4")
    ("X_12" . "x2") ("VX_12" . "x2")
    ("B_16" . "b1") ("B_32" . "b2")
    ("D_20" . "d1") ("D_36" . "d2")
    ("L4_8" . "l1") ("L4_12" . "l2") ("L8_8" . "l")
    ("I8_8" . "i2") ("U8_8" . "i2") ("I8_32" . "i2") ("U8_32" . "i2")
    ("I16_16" . "i2") ("U16_16" . "i2") ("I16_32" . "i2") ("U16_32" . "i2")
    ("I32_16" . "i2") ("U32_16" . "i2")
    ("J12_12" . "ri12") ("J16_16" . "ri") ("J16_32" . "ri") ("J24_24" . "ri24") ("J32_16" . "ri")
    ("U12_16" . "u12") ("U16_20" . "u16")
    ("U4_8" . "m1") ("U4_12" . "m2") ("U4_16" . "m3") ("U4_20" . "m4")
    ("U4_24" . "m5") ("U4_28" . "m6") ("U4_32" . "m7") ("U4_36" . "m8")
    ("U8_16" . "i3") ("U8_24" . "i4") ("U8_28" . "i5")))

(defun s390-vector-op-p (op)
  (or (prefixp "V_" op) (prefixp "VX_" op)))

;;; ---- parsing opcodes/s390-opc.txt -----------------------------------------

(defstruct (s390-entry (:constructor make-s390-entry (index opcode mnemonic fmt desc cpu modes len mask match ops)))
  index opcode mnemonic fmt desc cpu modes len mask match ops (enc "") (also nil))

(defun s390-parse-hex-opcode (opc len)
  "Convert hex opcode string OPC (with optional '?' wildcard nibbles) into a big-endian (8*LEN)-bit integer."
  (let* ((want (* len 2))
         (v 0)
         (n (length opc)))
    (when (> n want) (die "s390: opcode ~A longer than ~D bytes" opc len))
    (dotimes (i want v)
      (let* ((ch (if (< i n) (char opc i) #\0))
             (d (cond ((char= ch #\?) 0)
                      ((digit-char-p ch 16))
                      (t (die "s390: bad hex char ~S in opcode ~A" ch opc)))))
        (setq v (logior (ash v 4) d))))))

(defun s390-parse-txt-line (line)
  "Parse one non-comment line of s390-opc.txt -> (values opc mn fmt desc cpu modes) or NIL."
  (let ((l (trim line)))
    (when (or (zerop (length l)) (char= (char l 0) #\#))
      (return-from s390-parse-txt-line nil))
    (let* ((q1 (or (position #\" l) (die "s390: missing opening quote in ~A" l)))
           (q2 (or (position #\" l :start (1+ q1)) (die "s390: missing closing quote in ~A" l)))
           (head (split (subseq l 0 q1) " 	"))
           (desc (subseq l (1+ q1) q2))
           (tail (split (subseq l (1+ q2)) " 	")))
      (unless (= (length head) 3) (die "s390: bad header fields in ~A" l))
      (unless (>= (length tail) 2) (die "s390: bad trailing fields in ~A" l))
      (values (first head) (second head) (third head) desc (first tail) (split (second tail) ",")))))

(defun s390-build-enc (e operands)
  "Construct MSB-first definsn encoding string for canonical entry E."
  (let* ((len (s390-entry-len e))
         (nbits (* len 8))
         (mask (s390-entry-mask e))
         (match (s390-entry-match e))
         (owner (make-array nbits :initial-element nil)) ; MSB-0 indexed: 0 is MSB, nbits-1 is LSB
         (has-vec nil))
    (dolist (op (s390-entry-ops e))
      (when (s390-vector-op-p op) (setq has-vec t))
      (let ((def (or (gethash op operands) (die "s390: ~A: unknown operand ~A" (s390-entry-mnemonic e) op))))
        (destructuring-bind (bits shift) def
          (when (> (+ shift bits) nbits)
            (die "s390: ~A: operand ~A (~D+@~D) exceeds ~D bits" (s390-entry-mnemonic e) op bits shift nbits))
          (if (string= op "D20_20")
              (progn
                (loop for p from shift below (+ shift 12)
                      do (let ((lsb (- (1- nbits) p)))
                           (when (logbitp lsb mask) (die "s390: ~A: D20_20 overlaps mask" (s390-entry-mnemonic e)))
                           (when (aref owner p) (die "s390: ~A: D20_20 overlaps ~A" (s390-entry-mnemonic e) (aref owner p)))
                           (setf (aref owner p) "dl")))
                (loop for p from (+ shift 12) below (+ shift 20)
                      do (let ((lsb (- (1- nbits) p)))
                           (when (logbitp lsb mask) (die "s390: ~A: D20_20 overlaps mask" (s390-entry-mnemonic e)))
                           (when (aref owner p) (die "s390: ~A: D20_20 overlaps ~A" (s390-entry-mnemonic e) (aref owner p)))
                           (setf (aref owner p) "dh"))))
              (let ((fname (or (cdr (assoc op *s390-field-names* :test #'string=))
                               (die "s390: ~A: unmapped operand ~A" (s390-entry-mnemonic e) op))))
                (loop for p from shift below (+ shift bits)
                      do (let ((lsb (- (1- nbits) p)))
                           (when (logbitp lsb mask)
                             (die "s390: ~A: operand ~A overlaps mask bit ~D" (s390-entry-mnemonic e) op p))
                           (when (aref owner p)
                             (die "s390: ~A: operand ~A overlaps ~A" (s390-entry-mnemonic e) fname (aref owner p)))
                           (setf (aref owner p) fname))))))))
    ;; Vector formats carry RXB in bits 36..39 when unmarked by mask/operands
    (when (and has-vec (= nbits 48)
               (loop for p from 36 below 40
                     always (and (not (logbitp (- 47 p) mask)) (null (aref owner p)))))
      (loop for p from 36 below 40 do (setf (aref owner p) "rxb")))
    ;; Verify no duplicate non-contiguous field names
    (let ((seen nil) (parts nil) (p 0))
      (loop while (< p nbits)
            do (let ((lsb (- (1- nbits) p)))
                 (cond
                   ((logbitp lsb mask)
                    (push (with-output-to-string (s)
                            (loop while (and (< p nbits) (logbitp (- (1- nbits) p) mask))
                                  do (write-char (if (logbitp (- (1- nbits) p) match) #\1 #\0) s)
                                     (incf p)))
                          parts))
                   ((aref owner p)
                    (let ((f (aref owner p)) (start p))
                      (when (member f seen :test #'string=)
                        (die "s390: ~A: field ~A appears twice" (s390-entry-mnemonic e) f))
                      (push f seen)
                      (loop while (and (< p nbits) (equal (aref owner p) f)) do (incf p))
                      (push (format nil "~A:~D" f (- p start)) parts)))
                   (t
                    (push (with-output-to-string (s)
                            (loop while (and (< p nbits)
                                             (not (logbitp (- (1- nbits) p) mask))
                                             (null (aref owner p)))
                                  do (write-char #\. s) (incf p)))
                          parts)))))
      (format nil "~{~A~^ ~}" (nreverse parts)))))

(defparameter *s390-cpu-order*
  '("g5" "g6" "z900" "z990" "z9-109" "z9-ec" "z10" "z196" "zEC12" "z13" "arch12" "arch13" "arch14" "arch15"))

(defun s390-cpu-rank (cpu)
  (or (position cpu *s390-cpu-order* :test #'string=)
      (die "s390: unknown CPU level ~A" cpu)))

(defun s390-lisp-string (s)
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across s do (when (find c "\"\\") (write-char #\\ o)) (write-char c o))
    (write-char #\" o)))

(defun s390-keyword (s)
  (substitute #\- #\_ (string-downcase s)))

(defun s390 ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (entries nil)
         (idx 0))
    (multiple-value-bind (operands instrs masks)
        (s390-parse-opc-c (format nil "~A/opcodes/s390-opc.c" dir))
      (dolist (line (file-lines (format nil "~A/opcodes/s390-opc.txt" dir)))
        (multiple-value-bind (opc mn fmt desc cpu modes) (s390-parse-txt-line line)
          (when (and opc (not (find #\* mn)) (not (find #\$ mn)))
            (let ((idef (or (gethash fmt instrs) (die "s390: unknown format ~A for ~A" fmt mn)))
                  (mbytes (or (gethash fmt masks) (die "s390: missing mask for ~A" fmt))))
              (let* ((len (car idef))
                     (ops (cdr idef))
                     (mask 0))
                (dotimes (k len)
                  (setq mask (logior (ash mask 8) (nth k mbytes))))
                (let ((match (logand (s390-parse-hex-opcode opc len) mask)))
                  (push (make-s390-entry idx opc mn fmt desc cpu modes len mask match ops) entries)
                  (incf idx)))))))
      (setq entries (coerce (nreverse entries) 'simple-vector))
      ;; Group by (len, mask, match)
      (let* ((ne (length entries))
             (by-key (make-hash-table :test #'equal))
             (keys-by-len (make-hash-table))
             (canon nil))
        (dotimes (i ne)
          (let* ((e (aref entries i))
                 (k (list (s390-entry-len e) (s390-entry-mask e) (s390-entry-match e))))
            (unless (gethash k by-key)
              (push k (gethash (s390-entry-len e) keys-by-len)))
            (push e (gethash k by-key))))
        ;; Reverse each key's list to preserve s390-opc.txt order; collect canonical keys
        (dolist (len '(2 4 6))
          (let ((lkeys (nreverse (gethash len keys-by-len))))
            (dolist (k lkeys)
              (setf (gethash k by-key) (nreverse (gethash k by-key))))
            ;; A key k=(len, mk, mt) is canonical iff no other key k2=(len, mk2, mt2) strictly subsumes it
            (let ((lcanon nil))
              (dolist (k lkeys)
                (destructuring-bind (l mk mt) k
                  (declare (ignore l))
                  (let ((holder (find-if (lambda (k2)
                                           (destructuring-bind (l2 mk2 mt2) k2
                                             (declare (ignore l2))
                                             (and (/= mk2 mk)
                                                  (= (logand mk mk2) mk2)
                                                  (= (logand mt mk2) mt2))))
                                         lkeys)))
                    (if holder
                        ;; Record subsumed mnemonics under their canonical holder (resolved below)
                        nil
                        (push k lcanon)))))
              (setq lcanon (nreverse lcanon))
              ;; Attach subsumed entries to their unique canonical holder
              (dolist (k lkeys)
                (unless (member k lcanon :test #'equal)
                  (destructuring-bind (l mk mt) k
                    (declare (ignore l))
                    (let ((ch (find-if (lambda (ck)
                                         (destructuring-bind (l2 mk2 mt2) ck
                                           (declare (ignore l2))
                                           (and (= (logand mk mk2) mk2)
                                                (= (logand mt mk2) mt2))))
                                       lcanon)))
                      (when ch
                        (let ((primary (first (gethash ch by-key))))
                          (dolist (sub (gethash k by-key))
                            (when (< (s390-cpu-rank (s390-entry-cpu sub)) (s390-cpu-rank (s390-entry-cpu primary)))
                              (setf (s390-entry-cpu primary) (s390-entry-cpu sub)))
                            (dolist (m (s390-entry-modes sub))
                              (unless (member m (s390-entry-modes primary) :test #'string=)
                                (setf (s390-entry-modes primary)
                                      (sort (cons m (s390-entry-modes primary)) #'string<))))
                            (push (s390-entry-mnemonic sub) (s390-entry-also primary)))))))))
              ;; Also attach same-key aliases
              (dolist (ck lcanon)
                (let* ((grp (gethash ck by-key))
                       (primary (first grp)))
                  (dolist (sub (rest grp))
                    (push (s390-entry-mnemonic sub) (s390-entry-also primary)))
                  (setf (s390-entry-also primary)
                        (remove (s390-entry-mnemonic primary)
                                (remove-duplicates (nreverse (s390-entry-also primary)) :test #'string=)
                                :test #'string=))
                  (push primary canon)))
              ;; Verify zero overlaps among canonical keys of this length
              (loop for (k1 . rest) on lcanon
                    do (destructuring-bind (l1 mk1 mt1) k1
                         (declare (ignore l1))
                         (dolist (k2 rest)
                           (destructuring-bind (l2 mk2 mt2) k2
                             (declare (ignore l2))
                             (when (zerop (logand (logxor mt1 mt2) mk1 mk2))
                               (die "s390: canonical overlap (~D B): ~A and ~A"
                                    len
                                    (s390-entry-mnemonic (first (gethash k1 by-key)))
                                    (s390-entry-mnemonic (first (gethash k2 by-key))))))))))))
        (setq canon (sort canon #'< :key #'s390-entry-index))
        ;; Verify unique canonical names and build encoding strings
        (let ((names (make-hash-table :test #'equal)))
          (dolist (e canon)
            (let ((mn (s390-entry-mnemonic e)))
              (when (gethash mn names) (die "s390: duplicate canonical mnemonic ~A" mn))
              (setf (gethash mn names) t)
              (setf (s390-entry-enc e) (s390-build-enc e operands)))))
        (emit-line ";;;; opcodes.lisp - S/390 and z/Architecture instruction encodings (generated, do not edit).")
        (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
        (emit-line ";;;;")
        (emit ";;;; GENERATED by tools/isagen (s390.lisp) from GNU binutils ~A, opcodes/s390-opc.txt~%" version)
        (emit-line ";;;; and opcodes/s390-opc.c (GPL-3.0-or-later) [BINUTILS].")
        (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target s390-regen")
        (emit-line ";;;; (src/isa/s390/README.md). Each form gives the instruction word MSB first")
        (emit-line ";;;; (tools/isagen/s390.lisp documents the field names), byte length (2, 4 or 6),")
        (emit-line ";;;; binutils format, minimum CPU level, modes, description and extended mnemonics.")
        (emit-line)
        (emit-line "(in-package :isa.s390)")
        (emit-line)
        (dolist (e canon)
          (emit "(defs390enc ~A \"~A\" :len ~D :fmt :~A :cpu :~A :modes (~{:~A~^ ~})~%  :doc ~A"
                (s390-entry-mnemonic e)
                (s390-entry-enc e)
                (s390-entry-len e)
                (s390-keyword (s390-entry-fmt e))
                (s390-keyword (s390-entry-cpu e))
                (s390-entry-modes e)
                (s390-lisp-string (s390-entry-desc e)))
          (when (s390-entry-also e)
            (emit "~%  :also (~{\"~A\"~^ ~})" (s390-entry-also e)))
          (emit-line ")"))))))

(s390)
