;;;; epiphany.lisp - GNU binutils' Adapteva Epiphany CGEN tables as src/isa/epiphany/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (binutils source root), version (binutils release).
;;;; Reads opcodes/epiphany-desc.c and opcodes/epiphany-opc.c and emits one
;;;; (defepenc NAME "32-BIT-PATTERN" :len N :mnem "MNEM" :fields (...)) form
;;;; per canonical non-alias instruction encoding (16-bit forms occupy bits 15..0
;;;; of the 32-bit little-endian fetch word with bits 31..16 don't-care).
;;;;
;;;; Output depends only on the input so a rerun writes identical bytes.

(in-package :isagen)

(defstruct (ep-ifmt (:conc-name epf-))
  (name "" :type string)
  (mask-len 0 :type fixnum)
  (len 0 :type fixnum)
  (mask 0 :type integer)
  (fields nil))

(defstruct (ep-row (:conc-name epr-))
  (cname "" :type string)
  (mnem "" :type string)
  (bits 0 :type fixnum)
  (val 0 :type integer)
  (mask 0 :type integer)
  (alias nil)
  (fields nil))

(defun ep-trim (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun ep-starts-with (s pre)
  (and (>= (length s) (length pre))
       (string= s pre :end1 (length pre))))

(defun ep-strip-comments (s)
  (with-output-to-string (out)
    (let ((n (length s)) (i 0) (in-str nil))
      (loop while (< i n) do
        (let ((c (char s i)))
          (cond
            (in-str
             (write-char c out)
             (when (and (char= c #\\) (< (1+ i) n))
               (incf i) (write-char (char s i) out))
             (when (char= c #\") (setq in-str nil))
             (incf i))
            ((char= c #\")
             (setq in-str t) (write-char c out) (incf i))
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
            (t (write-char c out) (incf i))))))))

(defun ep-parse-ifmts (text ctx)
  "parse static const CGEN_IFMT ifmt_* from epiphany-opc.c -> hash table name->ep-ifmt"
  (let ((tab (make-hash-table :test 'equal))
        (pos 0)
        (n (length text))
        (needle "static const CGEN_IFMT ifmt_"))
    (loop
      (let ((p (search needle text :start2 pos)))
        (unless p (return))
        (let* ((name-start (+ p (length needle)))
               (name-end (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab) (char= c #\=)))
                                      text :start name-start))
               (name (subseq text name-start name-end))
               (brace (position #\{ text :start name-end))
               (semi (search "};" text :start2 brace)))
          (unless (and brace semi) (die "~A: malformed ifmt_~A" ctx name))
          (let* ((body (subseq text (1+ brace) semi))
                 (fbrace (position #\{ body))
                 (head (split (subseq body 0 fbrace) ","))
                 (tail (subseq body fbrace))
                 (mlen (c-integer (ep-trim (first head)) ctx))
                 (blen (c-integer (ep-trim (second head)) ctx))
                 (mask (c-integer (ep-trim (third head)) ctx))
                 (flds nil)
                 (fp 0))
            (loop
              (let ((fpos (search "F (" tail :start2 fp)))
                (unless fpos (return))
                (let* ((fs (+ fpos 3))
                       (fe (position #\) tail :start fs))
                       (fname (ep-trim (subseq tail fs fe))))
                  (push fname flds)
                  (setq fp (1+ fe)))))
            (setf (gethash name tab)
                  (make-ep-ifmt :name name :mask-len mlen :len blen :mask mask
                                :fields (nreverse flds))))
          (setq pos (+ semi 2)))))
    tab))

(defun ep-parse-opcode-table (text ctx)
  "parse epiphany_cgen_insn_opcode_table[] -> list of (ifmt-name . base-value)"
  (let* ((start (search "epiphany_cgen_insn_opcode_table[MAX_INSNS]" text))
         (end (and start (search (format nil "~%};") text :start2 start))))
    (unless (and start end) (die "~A: cannot locate epiphany_cgen_insn_opcode_table" ctx))
    (let ((sec (subseq text start end))
          (out nil)
          (pos 0))
      (loop
        (let ((p (search "& ifmt_" sec :start2 pos)))
          (unless p (return))
          (let* ((ns (+ p 7))
                 (ne (position #\, sec :start ns))
                 (fmt (ep-trim (subseq sec ns ne)))
                 (ob (position #\{ sec :start ne))
                 (cb (position #\} sec :start ob))
                 (val (c-integer (ep-trim (subseq sec (1+ ob) cb)) ctx)))
            (push (cons fmt val) out)
            (setq pos (1+ cb)))))
      (nreverse out))))

(defun ep-parse-desc-table (text ctx)
  "parse epiphany_cgen_insn_table[] -> list of (eid cname mnem bits alias-p)"
  (let* ((start (search "epiphany_cgen_insn_table[MAX_INSNS]" text))
         (end (and start (search (format nil "~%};") text :start2 start))))
    (unless (and start end) (die "~A: cannot locate epiphany_cgen_insn_table" ctx))
    (let ((sec (subseq text start end))
          (out nil)
          (pos 0))
      ;; skip opening { and the null first entry
      (let ((first-brace (position #\{ sec)))
        (setq pos (1+ first-brace)))
      ;; scan each top-level { ... } inside the array
      (let ((n (length sec)) (first-row t))
        (loop while (< pos n) do
          (let ((ob (position #\{ sec :start pos)))
            (unless ob (return))
            (let ((depth 0) (j ob) (in-str nil))
              (loop while (< j n) do
                (let ((c (char sec j)))
                  (cond
                    (in-str (when (char= c #\") (setq in-str nil)))
                    ((char= c #\") (setq in-str t))
                    ((char= c #\{) (incf depth))
                    ((char= c #\})
                     (decf depth)
                     (when (zerop depth) (return)))))
                (incf j))
              (when (>= j n) (return))
              (let ((body (ep-trim (subseq sec (1+ ob) j))))
                (setq pos (1+ j))
                (if first-row
                    (setq first-row nil)
                    (let* ((c1 (position #\, body))
                           (eid (ep-trim (subseq body 0 c1)))
                           (q1 (position #\" body :start c1))
                           (q2 (position #\" body :start (1+ q1)))
                           (cname (subseq body (1+ q1) q2))
                           (q3 (position #\" body :start (1+ q2)))
                           (q4 (position #\" body :start (1+ q3)))
                           (mnem (subseq body (1+ q3) q4))
                           (c4 (position #\, body :start q4))
                           (c5 (position #\, body :start (1+ c4)))
                           (bits (c-integer (ep-trim (subseq body (1+ c4) c5)) ctx))
                           (rest (subseq body c5))
                           (is-alias (or (string= eid "-1")
                                         (not (null (search "ALIAS" rest))))))
                      (push (list eid cname mnem bits is-alias) out))))))))
      (nreverse out))))

(defun ep-relevant-fields (flds)
  "keep architectural operand fields (drop F_DC_* and F_OPC*)"
  (let ((out nil))
    (dolist (f flds)
      (unless (or (ep-starts-with f "F_DC_")
                  (ep-starts-with f "F_OPC")
                  (string= f "F_CONDCODE")
                  (string= f "F_WORDSIZE")
                  (string= f "F_STORE")
                  (string= f "F_TRAP_SWI_9_1")
                  (string= f "F_GIEN_GIDIS_9_1"))
        (push (intern (substitute #\- #\_ f) :keyword) out)))
    (nreverse out)))

(defun ep-pattern-string (val mask)
  "32-bit MSB-first pattern string with byte spaces"
  (with-output-to-string (out)
    (loop for bit from 31 downto 0 do
      (when (and (< bit 31) (zerop (mod (1+ bit) 8)))
        (write-char #\Space out))
      (write-char
       (if (logbitp bit mask)
           (if (logbitp bit val) #\1 #\0)
           #\-)
       out))))

(defun ep-format-sexp (x)
  (cond
    ((null x) "nil")
    ((keywordp x) (format nil ":~A" (string-downcase (symbol-name x))))
    ((consp x) (format nil "(~{~A~^ ~})" (mapcar #'ep-format-sexp x)))
    (t (format nil "~S" x))))

(defun epiphany ()
  (let* ((dir (setting "dir"))
         (ver (or (setting "version") "unknown"))
         (opc-path (format nil "~A/opcodes/epiphany-opc.c" dir))
         (desc-path (format nil "~A/opcodes/epiphany-desc.c" dir))
         (opc-text (ep-strip-comments (file-string opc-path)))
         (desc-text (ep-strip-comments (file-string desc-path)))
         (ifmts (ep-parse-ifmts opc-text opc-path))
         (op-rows (ep-parse-opcode-table opc-text opc-path))
         (desc-rows (ep-parse-desc-table desc-text desc-path)))
    (unless (= (length op-rows) (length desc-rows))
      (die "epiphany: table mismatch (opc=~D desc=~D)" (length op-rows) (length desc-rows)))
    (let ((canon nil))
      (loop for d in desc-rows
            for o in op-rows do
              (destructuring-bind (eid cname mnem bits is-alias) d
                (declare (ignore eid))
                (unless is-alias
                  (let* ((ifmt (gethash (car o) ifmts))
                         (val (cdr o))
                         (mask (epf-mask ifmt)))
                    (push (make-ep-row
                           :cname (string-downcase cname)
                           :mnem mnem
                           :bits bits
                           :val val
                           :mask mask
                           :fields (ep-relevant-fields (epf-fields ifmt)))
                          canon)))))
      (setq canon (nreverse canon))
      ;; verify zero pairwise bit-pattern overlaps
      (loop for tail on canon
            for a = (first tail) do
              (dolist (b (rest tail))
                (let ((common (logand (epr-mask a) (epr-mask b))))
                  (when (= (logand (epr-val a) common) (logand (epr-val b) common))
                    (die "epiphany: overlap ~A (#x~8,'0X/#x~8,'0X) vs ~A (#x~8,'0X/#x~8,'0X)"
                         (epr-cname a) (epr-val a) (epr-mask a)
                         (epr-cname b) (epr-val b) (epr-mask b))))))
      (emit ";;;; opcodes.lisp - Adapteva Epiphany instruction encodings (generated, do not edit).~%")
      (emit ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%")
      (emit ";;;;~%")
      (emit ";;;; GENERATED by tools/isagen (epiphany.lisp) from GNU binutils ~A~%" ver)
      (emit ";;;; opcodes/epiphany-desc.c and opcodes/epiphany-opc.c (GPL-3.0-or-later).~%")
      (emit ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target epiphany-regen~%")
      (emit ";;;; (src/isa/epiphany/README.md).~%")
      (emit "~%")
      (emit "(in-package :isa.epiphany)~%")
      (emit "~%")
      (dolist (r canon)
        (emit "(defepenc ~A ~S :len ~D :mnem ~S :fields ~A)~%"
              (epr-cname r)
              (ep-pattern-string (epr-val r) (epr-mask r))
              (floor (epr-bits r) 8)
              (epr-mnem r)
              (ep-format-sexp (epr-fields r)))))))

(epiphany)
