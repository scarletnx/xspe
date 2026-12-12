;;;; amd29k.lisp - the AMD Am29000/Am29050 opcode table of GNU binutils 2.15 as src/isa/amd29k/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (GNU binutils 2.15's include/opcode/a29k.h, GPL-2.0-or-later), version (the binutils version),
;;;; targets (NAME:FEAT,.../NAME:FEAT... : the models of src/isa/amd29k/model, apart by '/').
;;;;
;;;; It reads a29k_opcodes[] and emits one
;;;;
;;;;   (defa29kenc add "00010100 rc:8 ra:8 rb:8" :in (:am29000 :am29050)
;;;;     :op #x14 :args "c,a,b")
;;;;
;;;; per distinct 8-bit primary opcode (bits 31..24 of the 32-bit big-endian instruction word), sorted by :op.
;;;; Assembler alias nop (#x70400101 = aseq #x40, gr1, gr1) is recorded under aseq's :also so all 200 primary
;;;; opcodes are pairwise disjoint. Immediate and absolute variants sharing a mnemonic with a register or
;;;; PC-relative form are suffixed .i and .a respectively.
;;;;
;;;; Model gating: am29000 carries the Am29000 + Am29027 base instruction set (186 opcodes); am29050 adds
;;;; the Am29050 extensions (consthz, orn/orn.i, iretinv, multm, multmu, class, sqrt, fdmul, fmac, dmac,
;;;; fmsm, dmsm, mfacc, mtacc; 200 opcodes total).
;;;;
;;;; The output depends only on the table, so a rerun gives identical bytes.

(in-package :isagen)

(defparameter *am29050-only*
  '("class" "consthz" "dmac" "dmsm" "fdmul" "fmac" "fmsm" "iretinv"
    "mfacc" "mtacc" "multm" "multmu" "orn" "orn.i" "sqrt"))

(defun a29k-strip-comments (text)
  (let ((n (length text)))
    (with-output-to-string (o)
      (let ((i 0))
        (loop while (< i n)
              do (let ((c (char text i)))
                   (cond ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\*))
                          (let ((e (or (search "*/" text :start2 (+ i 2)) (die "amd29k: open comment"))))
                            (write-char #\Space o)
                            (loop for k from i below e
                                  when (char= (char text k) #\Newline) do (write-char #\Newline o))
                            (setq i (+ e 2))))
                         ((char= c #\")
                          (let ((j (1+ i)))
                            (loop while (and (< j n) (char/= (char text j) #\"))
                                  do (when (char= (char text j) #\\) (incf j)) (incf j))
                            (write-string (subseq text i (min n (1+ j))) o)
                            (setq i (1+ j))))
                         (t (write-char c o) (incf i)))))))))

(defun a29k-read-string (s what)
  (scan-skip-space s)
  (scan-expect s #\" what)
  (let* ((start (scan-pos s))
         (end (or (position #\" (scan-text s) :start start) (die "amd29k: open string in ~A" what))))
    (setf (scan-pos s) (1+ end))
    (subseq (scan-text s) start end)))

(defun a29k-parse-table (path)
  "parse a29k_opcodes[] as a list of (name opcode args)"
  (let* ((clean (a29k-strip-comments (file-string path)))
         (s (make-scan clean))
         (out nil))
    (scan-find s "a29k_opcodes[]" "a29k_opcodes[]")
    (scan-find s "=" "a29k_opcodes[] =")
    (scan-skip-space s)
    (scan-expect s #\{ "a29k_opcodes")
    (loop
      (scan-skip-space s)
      (when (eql (scan-peek s) #\}) (return))
      (scan-expect s #\{ "a29k_opcodes entry")
      (let* ((name (a29k-read-string s "name"))
             (opc  (progn (scan-expect s #\, name) (scan-c-integer s name)))
             (args (progn (scan-expect s #\, name) (a29k-read-string s name))))
        (scan-skip-space s)
        (scan-expect s #\} name)
        (scan-skip-space s)
        (when (eql (scan-peek s) #\,) (incf (scan-pos s)))
        (unless (zerop (length name))
          (push (list name opc args) out))))
    (nreverse out)))

(defun a29k-bits8 (v)
  (with-output-to-string (o)
    (loop for b from 7 downto 0
          do (write-char (if (logbitp b v) #\1 #\0) o))))

(defun a29k-pattern (op8 args)
  "build 32-bit MSB-first encoding string from OP8 and binutils ARGS descriptor"
  (let ((body
          (cond ((string= args "")            "........ ........ ........")
                ((string= args "c,a,b")       "rc:8 ra:8 rb:8")
                ((string= args "c,a,i")       "rc:8 ra:8 imm:8")
                ((string= args "v,a,b")       "vn:8 ra:8 rb:8")
                ((string= args "v,a,i")       "vn:8 ra:8 imm:8")
                ((string= args "c,b")         "rc:8 ........ rb:8")
                ((string= args "c,i")         "rc:8 ........ imm:8")
                ((string= args "c,a")         "rc:8 ra:8 ........")
                ((string= args "a,b")         "........ ra:8 rb:8")
                ((string= args "b")           "........ ........ rb:8")
                ((or (string= args "a,x")
                     (string= args "a,h")
                     (string= args "a,X")
                     (string= args "a,P")
                     (string= args "a,A"))    "immh:8 ra:8 imml:8")
                ((or (string= args "P")
                     (string= args "A"))      "immh:8 ........ imml:8")
                ((string= args "s,x")         "immh:8 sa:8 imml:8")
                ((string= args "c,s")         "rc:8 sa:8 ........")
                ((string= args "s,b")         "........ sa:8 rb:8")
                ((string= args "e,n,a,b")     "ce:1 ctl:7 ra:8 rb:8")
                ((string= args "e,n,a,i")     "ce:1 ctl:7 ra:8 imm:8")
                ((string= args "I")           "...... id:2 ........ ........")
                ((string= args "c,a,f")       "rc:8 ra:8 ...... fs:2")
                ((string= args "c,a,u,r,d,f") "rc:8 ra:8 ui:1 rnd:3 fd:2 fs:2")
                ((string= args "F,C,a,b")     ".. func:4 acn:2 ra:8 rb:8")
                ((string= args "c,d,f")       "rc:8 ........ .... fd:2 fs:2")
                ((string= args "a,d,f")       "........ ra:8 .... fd:2 fs:2")
                (t (die "amd29k: unknown args pattern ~S for op #x~2,'0X" args op8)))))
    (concatenate 'string (a29k-bits8 op8) " " body)))

(defun a29k-sym-name (name args)
  "disambiguate immediate (.i) and absolute (.a) forms that share NAME with reg/PC-rel forms"
  (cond ((and (position #\i args) (not (string= name "mtsrim")))
         (concatenate 'string name ".i"))
        ((position #\A args)
         (concatenate 'string name ".a"))
        (t name)))

(defun a29k-targets (spec)
  (mapcar (lambda (tg)
            (let ((colon (position #\: tg)))
              (unless (and colon (plusp colon)) (die "amd29k: bad target ~A" tg))
              (cons (subseq tg 0 colon)
                    (mapcar (lambda (f) (intern (string-upcase f) :keyword))
                            (split (subseq tg (1+ colon)) ",")))))
          (split spec "/")))

(defun a29k-models-for (symname targets)
  (let ((need (if (member symname *am29050-only* :test #'string=) :am29050 :base)))
    (loop for (m . feats) in targets
          when (member need feats) collect (intern (string-upcase m) :keyword))))

(defun amd29k ()
  (let* ((path (need-setting "in"))
         (version (need-setting "version"))
         (targets (a29k-targets (need-setting "targets")))
         (raw (a29k-parse-table path))
         (by-op (make-hash-table :test #'eql))
         (ops nil))
    (dolist (e raw)
      (destructuring-bind (name opc args) e
        (let* ((op8 (logand (ash opc -24) #xFF))
               (rec (gethash op8 by-op)))
          (cond ((string= name "nop")
                 ;; nop (#x70400101) is an alias of aseq #x40, gr1, gr1
                 (if rec
                     (setf (fourth rec) (append (fourth rec) (list "nop")))
                     (setf (gethash op8 by-op) (list "aseq" op8 "v,a,b" (list "nop")))))
                (rec
                 ;; if nop arrived first, fill in canonical aseq entry; otherwise forbid duplicate op8
                 (unless (and (string= (first rec) "aseq") (string= name "aseq"))
                   (die "amd29k: duplicate opcode #x~2,'0X (~A vs ~A)" op8 (first rec) name))
                 (setf (third rec) args))
                (t
                 (let ((sn (a29k-sym-name name args)))
                   (setf (gethash op8 by-op) (list sn op8 args nil))
                   (push op8 ops)))))))
    ;; verify unique instruction names
    (let ((seen-names (make-hash-table :test #'equal))
          (recs (sort (mapcar (lambda (k) (gethash k by-op)) ops) #'< :key #'second)))
      (dolist (r recs)
        (when (gethash (first r) seen-names)
          (die "amd29k: duplicate mnemonic ~A" (first r)))
        (setf (gethash (first r) seen-names) t))
      (emit-line ";;;; opcodes.lisp - AMD Am29000/Am29050 instruction encodings (generated, do not edit).")
      (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
      (emit-line ";;;;")
      (emit ";;;; GENERATED by tools/isagen (amd29k.lisp) from GNU binutils ~A, include/opcode/a29k.h~%" version)
      (emit-line ";;;; (GPL-2.0-or-later) [BINUTILS215].")
      (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target amd29k-regen")
      (emit-line ";;;; (src/isa/amd29k/README.md). Each entry gives the 32-bit big-endian encoding")
      (emit-line ";;;; (bits 31..24 primary opcode, bits 23..0 operand fields), applicable models,")
      (emit-line ";;;; :op (primary opcode byte) and binutils' :args descriptor.")
      (emit-line)
      (emit-line "(in-package :isa.amd29k)")
      (emit-line)
      (dolist (r recs)
        (destructuring-bind (sn op8 args aliases) r
          (let ((pat (a29k-pattern op8 args))
                (models (a29k-models-for sn targets)))
            (emit "(defa29kenc ~A ~S :in (~{:~A~^ ~})~%"
                  sn pat (mapcar (lambda (m) (string-downcase (symbol-name m))) models))
            (emit "  :op #x~2,'0X :args ~S" op8 args)
            (when aliases
              (emit " :also (~{~S~^ ~})" aliases))
            (emit ")~%")))))))

(amd29k)
