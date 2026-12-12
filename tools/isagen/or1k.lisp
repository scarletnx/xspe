;;;; or1k.lisp - the OpenRISC 1000 opcode table of GNU binutils as src/isa/or1k/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (binutils' root, GPL-3.0-or-later), version (the binutils version).
;;;; It reads opcodes/or1k-desc.c (field positions, multi-ifields, instruction names and
;;;; attributes) and opcodes/or1k-opc.c (formats ifmt_* and or1k_cgen_insn_opcode_table[])
;;;; and writes one
;;;;
;;;;   (defor1kenc l-add "111000 rd:5 ra:5 rb:5 0000000 0000" :ext :orbis32 :mnem "l.add")
;;;;
;;;; per unique canonical 32-bit big-endian encoding in definsn notation (MSB first).
;;;;
;;;; Errata:
;;;;   ifmt_l_swa in binutils 2.44 opcodes/or1k-opc.c lists F_SIMM16 (bits 15:0, overlapping
;;;;   F_R3 at 15:11) instead of F_SIMM16_SPLIT (bits 25:21 and 10:0), even though l.swa's
;;;;   syntax and semantics in cpu/or1korbis.cpu use simm16-split [OR1KARCH]. Corrected here
;;;;   while reading ifmt_l_swa; stops if a newer binutils already fixed it.
;;;;
;;;; The output depends only on the tables, so a rerun gives identical bytes.

(in-package :isagen)

(defun or1k-strip-comments (text)
  (with-output-to-string (o)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\*))
                        (let ((e (search "*/" text :start2 (+ i 2))))
                          (unless e (die "an open comment"))
                          (write-char #\Space o)
                          (setq i (+ e 2))))
                       ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\/))
                        (setq i (or (position #\Newline text :start i) n)))
                       ((char= c #\")
                        (let ((j (1+ i)))
                          (loop while (and (< j n) (char/= (char text j) #\"))
                                do (when (char= (char text j) #\\) (incf j)) (incf j))
                          (write-string (subseq text i (min n (1+ j))) o)
                          (setq i (1+ j))))
                       (t (write-char c o) (incf i))))))))

(defun or1k-ident-char-p (c) (or (alphanumericp c) (char= c #\_)))

(defun or1k-tok (s)
  (scan-skip-space s)
  (let ((c (scan-peek s)) (text (scan-text s)))
    (cond ((null c) nil)
          ((char= c #\")
           (let ((out (make-string-output-stream)))
             (incf (scan-pos s))
             (loop (let ((d (scan-peek s)))
                     (unless d (die "open string"))
                     (incf (scan-pos s))
                     (cond ((char= d #\") (return))
                           ((char= d #\\) (write-char (scan-peek s) out) (incf (scan-pos s)))
                           (t (write-char d out)))))
             (cons :str (get-output-stream-string out))))
          ((char= c #\')
           (incf (scan-pos s))
           (let ((ch (scan-peek s)))
             (when (eql ch #\\) (incf (scan-pos s)) (setq ch (scan-peek s)))
             (incf (scan-pos s))
             (scan-expect s #\' "char literal")
             (cons :chr ch)))
          ((digit-char-p c)
           (let ((v (scan-c-integer s "number")))
             (loop while (and (scan-peek s) (find (scan-peek s) "uUlL")) do (incf (scan-pos s)))
             (cons :int v)))
          ((or1k-ident-char-p c)
           (let ((start (scan-pos s)))
             (loop while (and (scan-peek s) (or1k-ident-char-p (scan-peek s))) do (incf (scan-pos s)))
             (cons :id (subseq text start (scan-pos s)))))
          (t (incf (scan-pos s)) c))))

(defun or1k-braced (s)
  "parse a C { ... } initializer into nested lists of tokens"
  (let ((tok (or1k-tok s)))
    (unless (eql tok #\{) (die "'{' expected at \"~A\"" (scan-near s))))
  (let ((out nil) (cur nil))
    (loop
      (let ((save (scan-pos s)) (tok (or1k-tok s)))
        (cond ((null tok) (die "open braced initializer"))
              ((eql tok #\}) (when cur (push (nreverse cur) out)) (return (nreverse out)))
              ((eql tok #\,) (when cur (push (nreverse cur) out)) (setq cur nil))
              ((eql tok #\{)
               (setf (scan-pos s) save)
               (let ((sub (or1k-braced s)))
                 (if cur
                     (push sub cur)
                     (progn
                       (push sub out)
                       (let ((save2 (scan-pos s)) (next (or1k-tok s)))
                         (unless (eql next #\,) (setf (scan-pos s) save2)))))))
              (t (push tok cur)))))))

(defun or1k-parse-iflds (desc-text)
  "parse or1k_cgen_ifld_table[] -> hash table of F_NAME -> (msb width)"
  (let ((s (make-scan desc-text))
        (tbl (make-hash-table :test 'equal)))
    (scan-find s "or1k_cgen_ifld_table[] =" "or1k_cgen_ifld_table")
    (dolist (row (or1k-braced s) tbl)
      ;; { OR1K_F_R1, "f-r1", 0, 32, 25, 5, ... }
      (when (>= (length row) 6)
        (let ((id (and (consp (first row)) (cdr (first (first row)))))
              (msb (and (consp (fifth row)) (cdr (first (fifth row)))))
              (wid (and (consp (sixth row)) (cdr (first (sixth row))))))
          (when (and (stringp id) (prefixp "OR1K_" id) (integerp msb) (integerp wid) (plusp wid))
            (setf (gethash (subseq id 5) tbl) (list msb wid))))))))

(defun or1k-parse-multis (desc-text)
  "parse OR1K_F_*_MULTI_IFIELD[] -> hash table of F_NAME -> (sub-field-names...)"
  (let ((s (make-scan desc-text))
        (tbl (make-hash-table :test 'equal)))
    (loop
      (let ((at (search "_MULTI_IFIELD [] =" (scan-text s) :start2 (scan-pos s))))
        (unless at (return tbl))
        ;; scan backwards to find OR1K_F_...
        (let* ((start (let ((p at))
                        (loop while (and (> p 0) (or1k-ident-char-p (char (scan-text s) (1- p)))) do (decf p))
                        p))
               (full (subseq (scan-text s) start at))
               (fname (if (prefixp "OR1K_" full) (subseq full 5) full)))
          (setf (scan-pos s) (+ at 18))
          (let ((subs nil))
            (dolist (row (or1k-braced s))
              ;; { 0, { &or1k_cgen_ifld_table[OR1K_F_IMM16_25_5] } }
              (let ((txt (format nil "~S" row)))
                (let ((idx (search "OR1K_F_" txt)))
                  (when idx
                    (let ((j (+ idx 5)))
                      (loop while (and (< j (length txt)) (or1k-ident-char-p (char txt j))) do (incf j))
                      (push (subseq txt (+ idx 5) j) subs))))))
            (setf (gethash fname tbl) (nreverse subs))))))))

(defun or1k-parse-ifmts (opc-text)
  "parse static const CGEN_IFMT ifmt_* -> hash table of name -> (mask field-names...)"
  (let ((s (make-scan opc-text))
        (tbl (make-hash-table :test 'equal))
        (fixed-swa nil))
    (loop
      (let ((at (search "CGEN_IFMT ifmt_" (scan-text s) :start2 (scan-pos s))))
        (unless at (return))
        (setf (scan-pos s) (+ at 10))
        (let* ((name (cdr (or1k-tok s))))
          (scan-find s "=" name)
          (let* ((body (or1k-braced s))
                 (mask (cdr (first (third body))))
                 (flist (fourth body))
                 (fields nil))
            (dolist (item flist)
              ;; { F (F_OPCODE) } -> ((:id . "F") #\( (:id . "F_OPCODE") #\))
              (when (and (consp item) (consp (first item)))
                (let ((toks (first item)))
                  (when (and (consp (first toks)) (eq (car (first toks)) :id)
                             (string= (cdr (first toks)) "F"))
                    (push (cdr (third toks)) fields)))))
            (setq fields (nreverse fields))
            ;; Erratum: binutils 2.44 ifmt_l_swa lists F_SIMM16 instead of F_SIMM16_SPLIT
            (when (string= name "ifmt_l_swa")
              (unless (member "F_SIMM16" fields :test #'string=)
                (die "erratum on ifmt_l_swa no longer applies (binutils fixed it?): ~S" fields))
              (setq fields (substitute "F_SIMM16_SPLIT" "F_SIMM16" fields :test #'string=))
              (setq fixed-swa t))
            (setf (gethash name tbl) (cons mask fields))))))
    (unless fixed-swa
      (die "erratum on ifmt_l_swa did not match any format"))
    tbl))

(defun or1k-parse-insns (desc-text)
  "parse or1k_cgen_insn_table[] -> list of (name mnem attrs-str)"
  (let ((s (make-scan desc-text)) (out nil))
    (scan-find s "or1k_cgen_insn_table[MAX_INSNS] =" "or1k_cgen_insn_table")
    (dolist (row (or1k-braced s) (nreverse out))
      (let ((first-tok (and (consp (first row)) (first (first row)))))
        (if (and (consp first-tok) (eq (car first-tok) :id) (prefixp "OR1K_INSN_" (cdr first-tok)))
            (let ((name (cdr (first (second row))))
                  (mnem (cdr (first (third row))))
                  (attrs (format nil "~S" (fifth row))))
              (push (list name mnem attrs) out))
            (push nil out))))))

(defun or1k-parse-opcodes (opc-text)
  "parse or1k_cgen_insn_opcode_table[] -> list of (ifmt-name value)"
  (let ((s (make-scan opc-text)) (out nil))
    (scan-find s "or1k_cgen_insn_opcode_table[MAX_INSNS] =" "or1k_cgen_insn_opcode_table")
    (dolist (row (or1k-braced s) (nreverse out))
      (if (and (>= (length row) 4) (consp (third row)) (eql (first (third row)) #\&))
          (let ((ifmt (cdr (second (third row))))
                (val (cdr (first (first (fourth row))))))
            (push (list ifmt val) out))
          (push nil out)))))

(defun or1k-field-name (fname)
  "map CGEN field name F_* to clean definsn field name"
  (cond ((string= fname "F_R1") "rd")
        ((string= fname "F_R2") "ra")
        ((string= fname "F_R3") "rb")
        ((string= fname "F_DISP26") "disp26")
        ((string= fname "F_DISP21") "disp21")
        ((string= fname "F_UIMM16") "uimm16")
        ((string= fname "F_SIMM16") "simm16")
        ((string= fname "F_UIMM6") "uimm6")
        ((string= fname "F_IMM16_25_5") "immhi")
        ((string= fname "F_IMM16_10_11") "immlo")
        ((string= fname "F_RDOFF_10_1") "rdoff")
        ((string= fname "F_RAOFF_9_1") "raoff")
        ((string= fname "F_RBOFF_8_1") "rboff")
        (t (die "unexpected non-masked OR1K field ~A" fname))))

(defun or1k-build-encoding (name mask val fields iflds multis)
  "build 32-bit MSB-first definsn encoding string from MASK, VAL and expanded FIELDS"
  (let ((bit-owner (make-array 32 :initial-element nil))
        (expanded nil))
    (dolist (f fields)
      (let ((subs (gethash f multis)))
        (if subs
            (dolist (sub subs) (push sub expanded))
            (push f expanded))))
    ;; Place unmasked operand fields onto bit-owner[0..31]
    (dolist (f expanded)
      (let ((info (gethash f iflds)))
        (unless info (die "~A: unknown ifield ~A" name f))
        (destructuring-bind (msb wid) info
          (let* ((lsb (1+ (- msb wid)))
                 (fmask (ash (1- (ash 1 wid)) lsb)))
            ;; If all bits of F are covered by MASK, it's a fixed opcode/reserved field.
            (cond
              ((= (logand fmask mask) fmask) nil)
              ((zerop (logand fmask mask))
               (let ((fname (or1k-field-name f)))
                 (loop for b from msb downto lsb
                       do (when (aref bit-owner b)
                            (die "~A: bit ~D claimed by both ~A and ~A" name b (aref bit-owner b) fname))
                          (setf (aref bit-owner b) (list fname msb wid)))))
              (t (die "~A: field ~A partially overlaps mask #x~8,'0X" name f mask)))))))
    ;; Emit MSB (bit 31) down to LSB (bit 0)
    (with-output-to-string (o)
      (let ((b 31) (first t))
        (loop while (>= b 0)
              do (unless first (write-char #\Space o))
                 (setq first nil)
                 (cond
                   ((logbitp b mask)
                    (loop while (and (>= b 0) (logbitp b mask))
                          do (write-char (if (logbitp b val) #\1 #\0) o)
                             (decf b)))
                   ((aref bit-owner b)
                    (destructuring-bind (fname msb wid) (aref bit-owner b)
                      (unless (= b msb) (die "~A: misaligned field ~A at bit ~D" name fname b))
                      (format o "~A:~D" fname wid)
                      (decf b wid)))
                   (t (die "~A: bit ~D is neither in mask #x~8,'0X nor in any field" name b mask))))))))

(defun or1k-ext-of (name)
  (cond ((and (>= (length name) 3) (string= (subseq name (max 0 (- (length name) 4))) "-d32")) ":orfpx64a32")
        ((prefixp "lf-" name) ":orfpx32")
        (t ":orbis32")))

(defun or1k ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (desc-text (or1k-strip-comments (file-string (format nil "~A/opcodes/or1k-desc.c" dir))))
         (opc-text (or1k-strip-comments (file-string (format nil "~A/opcodes/or1k-opc.c" dir))))
         (iflds (or1k-parse-iflds desc-text))
         (multis (or1k-parse-multis desc-text))
         (ifmts (or1k-parse-ifmts opc-text))
         (insns (or1k-parse-insns desc-text))
         (opcodes (or1k-parse-opcodes opc-text))
         (seen (make-hash-table :test 'equal))
         (out nil))
    (unless (= (length insns) (length opcodes))
      (die "or1k-desc.c (~D) and or1k-opc.c (~D) entry counts differ" (length insns) (length opcodes)))
    (loop for insn in insns for op in opcodes
          when (and insn op)
          do (destructuring-bind (name mnem attrs) insn
               (destructuring-bind (ifmt-name val) op
                 (let ((fmt (gethash ifmt-name ifmts)))
                   (unless fmt (die "~A: unknown format ~A" name ifmt-name))
                   (let* ((mask (car fmt))
                          (fields (cdr fmt))
                          (key (list mask val))
                          (prev (gethash key seen)))
                     (if prev
                         (push mnem (sixth prev))
                         (let* ((enc (or1k-build-encoding name mask val fields iflds multis))
                                (ext (or1k-ext-of name))
                                (dslot (not (null (search "\"DELAY_SLOT\"" attrs))))
                                (rec (list name enc ext mnem dslot nil)))
                           (setf (gethash key seen) rec)
                           (push rec out))))))))
    (setq out (nreverse out))
    (emit-line ";;;; opcodes.lisp - OpenRISC 1000 instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (or1k.lisp) from GNU binutils ~A,~%" version)
    (emit-line ";;;; opcodes/or1k-desc.c and opcodes/or1k-opc.c (GPL-3.0-or-later) [BINUTILS],")
    (emit-line ";;;; with or1k.lisp's erratum on ifmt_l_swa [OR1KARCH].")
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target or1k-regen")
    (emit-line ";;;; (src/isa/or1k/README.md).")
    (emit-line)
    (emit-line "(in-package :isa.or1k)")
    (emit-line)
    (dolist (r out)
      (destructuring-bind (name enc ext mnem dslot also) r
        (emit "(defor1kenc ~A ~S :ext ~A :mnem ~S" name enc ext mnem)
        (when dslot (emit " :delay t"))
        (when also (emit " :also (~{~S~^ ~})" (nreverse also)))
        (emit-line ")")))))

(or1k)
