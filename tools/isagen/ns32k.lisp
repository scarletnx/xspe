;;;; ns32k.lisp - the National Semiconductor NS32000 opcode table of GNU binutils as src/isa/ns32k/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (binutils' include/opcode/ns32k.h, GPL-3.0-or-later), version (the binutils version),
;;;; targets (NAME:FEAT,.../NAME:FEAT... : the models of src/isa/ns32k/model, apart by '/').
;;;;
;;;; It reads ns32k_opcodes[] from include/opcode/ns32k.h (skipping the #ifdef SEQUENT_COMPATABILITY and
;;;; #ifdef NS32K_SVC_IMMED_OPERANDS alternative blocks so the standard National Semiconductor definitions
;;;; of bsr and svc are taken) and emits one
;;;;
;;;;   (defns32kenc addb "........ g1:5 g2:5 000000" :in (:ns32032 :ns32532)
;;;;     :hbytes 2 :idbits 6 :seed #x00000 :ops "1B2I" :im 1)
;;;;
;;;; per distinct instruction opcode, sorted by (hbytes, idbits, seed). The 24-bit encoding pattern is the
;;;; basic instruction header in little-endian byte order (byte2:byte1:byte0, bit 23 on the left, bit 0 on
;;;; the right): trailing bytes beyond :hbytes are '.' don't-care bits, inline operand fields are named
;;;; from the operand descriptor string :ops as in GNU binutils opcodes/ns32k-dis.c (g1/g2 general
;;;; addressing modes, q 4-bit quick immediate, preg/mreg processor/MMU register, reg 3-bit general
;;;; register, opt string/cache option bits, cfg setcfg flags), and the low :idbits bits are the fixed
;;;; opcode seed.
;;;;
;;;; Alias entries sharing an identical (idbits, seed) key (but for br) are merged into :also.
;;;; Model gating follows the Series 32000 architecture: ns32032 (NS32032 + NS32081) carries the base
;;;; instruction set, whilst ns32532 (NS32532 + NS32381) adds cinv and the NS32381 FPU instructions
;;;; (dotf/dotl, logbf/logbl, polyf/polyl, scalbf/scalbl).
;;;;
;;;; The output depends only on the table, so a rerun gives identical bytes.

(in-package :isagen)

(defparameter *ns32532-only*
  '("cinv" "dotf" "dotl" "logbf" "logbl" "polyf" "polyl" "scalbf" "scalbl"))

(defun ns32k-strip-comments (text)
  "strip /* ... */ C comments from TEXT preserving newlines"
  (let ((n (length text)))
    (with-output-to-string (o)
      (let ((i 0))
        (loop while (< i n)
              do (let ((c (char text i)))
                   (cond ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\*))
                          (let ((e (or (search "*/" text :start2 (+ i 2)) (die "ns32k: open comment"))))
                            (write-char #\Space o)
                            (loop for k from i below e
                                  when (char= (char text k) #\Newline) do (write-char #\Newline o))
                            (setq i (+ e 2))))
                         ((and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\/))
                          (setq i (or (position #\Newline text :start i) n)))
                         ((char= c #\")
                          (let ((j (1+ i)))
                            (loop while (and (< j n) (char/= (char text j) #\"))
                                  do (when (char= (char text j) #\\) (incf j)) (incf j))
                            (write-string (subseq text i (min n (1+ j))) o)
                            (setq i (1+ j))))
                         (t (write-char c o) (incf i)))))))))

(defun ns32k-preprocess (text)
  "drop #ifdef ... #else branches (keeping #else) inside ns32k_opcodes[]"
  (let ((lines (split text (string #\Newline)))
        (out nil)
        (stack nil))
    (flet ((active-p () (every #'first stack)))
      (dolist (ln lines)
        (let ((tr (trim ln)))
          (cond ((and (plusp (length tr)) (char= (char tr 0) #\#))
                 (let* ((rest (trim (subseq tr 1)))
                        (sp (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) rest))
                        (dir (if sp (subseq rest 0 sp) rest)))
                   (cond ((string= dir "ifdef")
                          ;; neither SEQUENT_COMPATABILITY nor NS32K_SVC_IMMED_OPERANDS nor comment is defined
                          (push (list nil nil) stack))
                         ((string= dir "ifndef")
                          (let ((ok (active-p)))
                            (push (list ok ok) stack)))
                         ((string= dir "else")
                          (let* ((top (pop stack))
                                 (parent (active-p))
                                 (ok (and parent (not (second top)))))
                            (push (list ok (or (second top) ok)) stack)))
                         ((string= dir "endif")
                          (pop stack)))))
                ((active-p)
                 (push ln out))))))
    (with-output-to-string (o)
      (dolist (ln (nreverse out))
        (write-string ln o)
        (write-char #\Newline o)))))

(defun ns32k-read-string (s what)
  (scan-skip-space s)
  (scan-expect s #\" what)
  (let* ((start (scan-pos s))
         (end (or (position #\" (scan-text s) :start start) (die "ns32k: open string in ~A" what))))
    (setf (scan-pos s) (1+ end))
    (subseq (scan-text s) start end)))

(defun ns32k-skip-to-brace-end (s)
  "skip remaining fields of a struct entry until matching '}'"
  (loop
    (scan-skip-space s)
    (let ((c (scan-peek s)))
      (cond ((null c) (die "ns32k: unexpected EOF in entry"))
            ((char= c #\}) (incf (scan-pos s)) (return))
            ((char= c #\")
             (ns32k-read-string s "field"))
            (t (incf (scan-pos s)))))))

(defun ns32k-parse-table (path)
  "parse ns32k_opcodes[] as a list of (name idbits opbits seed ops imsize)"
  (let* ((clean (ns32k-preprocess (ns32k-strip-comments (file-string path))))
         (s (make-scan clean))
         (out nil))
    (scan-find s "ns32k_opcodes[]=" "ns32k_opcodes[]")
    (scan-skip-space s)
    (scan-expect s #\{ "ns32k_opcodes")
    (loop
      (scan-skip-space s)
      (when (eql (scan-peek s) #\}) (return))
      (scan-expect s #\{ "ns32k_opcodes entry")
      (let* ((name (ns32k-read-string s "name"))
             (idbits (progn (scan-expect s #\, name) (scan-c-integer s name)))
             (opbits (progn (scan-expect s #\, name) (scan-c-integer s name)))
             (seed   (progn (scan-expect s #\, name) (scan-c-integer s name)))
             (ops    (progn (scan-expect s #\, name) (ns32k-read-string s name)))
             (imsize (progn (scan-expect s #\, name) (scan-c-integer s name))))
        (ns32k-skip-to-brace-end s)
        (scan-skip-space s)
        (when (eql (scan-peek s) #\,) (incf (scan-pos s)))
        (unless (member opbits '(8 16 24))
          (die "ns32k: unexpected opcode_size ~D for ~A" opbits name))
        (unless (<= idbits opbits)
          (die "ns32k: idbits ~D > opbits ~D for ~A" idbits opbits name))
        (push (list name idbits opbits seed ops imsize) out)))
    (nreverse out)))

(defun ns32k-bits-string (val width)
  "emit WIDTH bits of VAL MSB first"
  (with-output-to-string (o)
    (loop for b from (1- width) downto 0
          do (write-char (if (logbitp b val) #\1 #\0) o))))

(defun ns32k-encoding-string (name idbits opbits seed ops)
  "build the 24-bit MSB-first encoding string (byte2:byte1:byte0) for definsn"
  (let ((parts nil)
        (bit opbits)
        (gen-idx 0))
    ;; padding bytes above opbits (byte2 for 16-bit, byte2 and byte1 for 8-bit)
    (when (= opbits 8)
      (push "........" parts)
      (push "........" parts))
    (when (= opbits 16)
      (push "........" parts))
    ;; walk inline operand fields from bit=opbits downwards as in ns32k-dis.c
    (loop for i from 0 below (length ops) by 2
          do (let ((kind (char ops (1+ i))))
               (case kind
                 (#\f
                  ;; sfsr: 5 unused bits then gen2:5
                  (push "....." parts)
                  (decf bit 5)
                  (push "g2:5" parts)
                  (decf bit 5))
                 ((#\B #\W #\D #\F #\L #\I #\Z #\A)
                  (incf gen-idx)
                  (push (format nil "g~D:5" gen-idx) parts)
                  (decf bit 5))
                 ((#\q #\H)
                  (push "q:4" parts)
                  (decf bit 4))
                 (#\P
                  (push "preg:4" parts)
                  (decf bit 4))
                 (#\M
                  (push "mreg:4" parts)
                  (decf bit 4))
                 (#\C
                  (push "opt:4" parts)
                  (decf bit 4))
                 (#\r
                  (push "reg:3" parts)
                  (decf bit 3))
                 (#\O
                  (push "cfg:9" parts)
                  (decf bit 9))
                 (#\S
                  (push "opt:8" parts)
                  (decf bit 8))
                 ((#\d #\b #\p #\i #\u #\U #\g #\G)
                  ;; extension-stream operands consume 0 bits from the basic header
                  nil)
                 (t (die "ns32k: unknown operand code ~C in ~A (~S)" kind name ops)))))
    (when (< bit idbits)
      (die "ns32k: inline fields overflow seed in ~A (bit=~D < idbits=~D)" name bit idbits))
    (when (> bit idbits)
      ;; e.g. cinv has 1 unused bit between opt:4 and the 14-bit seed
      (push (make-string (- bit idbits) :initial-element #\.) parts))
    (push (ns32k-bits-string seed idbits) parts)
    (with-output-to-string (o)
      (let ((first t))
        (dolist (p (nreverse parts))
          (unless first (write-char #\Space o))
          (setq first nil)
          (write-string p o))))))

(defun ns32k-targets (spec)
  "parse TARGETS: ((model-name (:base ...)) ...)"
  (mapcar (lambda (tg)
            (let ((colon (position #\: tg)))
              (unless (and colon (plusp colon)) (die "ns32k: bad target ~A" tg))
              (cons (subseq tg 0 colon)
                    (mapcar (lambda (f) (intern (string-upcase f) :keyword))
                            (split (subseq tg (1+ colon)) ",")))))
          (split spec "/")))

(defun ns32k-models-for (name targets)
  (let ((need (if (member name *ns32532-only* :test #'string=) :ns32532 :base)))
    (loop for (m . feats) in targets
          when (member need feats) collect (intern (string-upcase m) :keyword))))

(defun ns32k ()
  (let* ((path (need-setting "in"))
         (version (need-setting "version"))
         (targets (ns32k-targets (need-setting "targets")))
         (raw (ns32k-parse-table path))
         ;; deduplicate by (idbits . seed), preferring canonical mnemonic "br" over "but"
         (by-key (make-hash-table :test #'equal))
         (keys nil))
    (dolist (e raw)
      (destructuring-bind (name idbits opbits seed ops imsize) e
        (let* ((k (cons idbits seed))
               (rec (gethash k by-key)))
          (if rec
              ;; merge alias; prefer "br" over "but" as primary mnemonic
              (if (string= name "br")
                  (let ((old-name (first rec)))
                    (setf (first rec) name
                          (seventh rec) (append (seventh rec) (list old-name))))
                  (unless (or (string= name (first rec))
                              (member name (seventh rec) :test #'string=))
                    (setf (seventh rec) (append (seventh rec) (list name)))))
              (progn
                (setf (gethash k by-key) (list name idbits opbits seed ops imsize nil))
                (push k keys))))))
    ;; verify pairwise disjointness of all (idbits, seed) keys
    (let ((recs (mapcar (lambda (k) (gethash k by-key)) keys)))
      (loop for tail on recs
            for a = (first tail)
            for ma = (1- (ash 1 (second a)))
            for sa = (fourth a)
            do (dolist (b (rest tail))
                 (let ((cm (logand ma (1- (ash 1 (second b))))))
                   (when (= (logand sa cm) (logand (fourth b) cm))
                     (die "ns32k: overlapping opcodes ~A and ~A" (first a) (first b))))))
      ;; deterministic sort by (opbits, idbits, seed)
      (setq recs (stable-sort recs
                              (lambda (a b)
                                (cond ((/= (third a) (third b)) (< (third a) (third b)))
                                      ((/= (second a) (second b)) (< (second a) (second b)))
                                      (t (< (fourth a) (fourth b)))))))
      (emit-line ";;;; opcodes.lisp - NS32000 instruction encodings (generated, do not edit).")
      (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
      (emit-line ";;;;")
      (emit ";;;; GENERATED by tools/isagen (ns32k.lisp) from GNU binutils ~A, include/opcode/ns32k.h~%" version)
      (emit-line ";;;; (GPL-3.0-or-later) [BINUTILS].")
      (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target ns32k-regen")
      (emit-line ";;;; (src/isa/ns32k/README.md). Each entry gives the 24-bit basic instruction header")
      (emit-line ";;;; in little-endian byte order (byte2:byte1:byte0, MSB first), the models that")
      (emit-line ";;;; implement it, :hbytes (1, 2 or 3 header bytes), :idbits, :seed, binutils'")
      (emit-line ";;;; operand descriptor :ops, and :im (immediate size in bytes).")
      (emit-line)
      (emit-line "(in-package :isa.ns32k)")
      (emit-line)
      (dolist (r recs)
        (destructuring-bind (name idbits opbits seed ops imsize aliases) r
          (let ((enc (ns32k-encoding-string name idbits opbits seed ops))
                (models (ns32k-models-for name targets)))
            (emit "(defns32kenc ~A ~S :in (~{:~A~^ ~})~%"
                  name enc (mapcar (lambda (m) (string-downcase (symbol-name m))) models))
            (emit "  :hbytes ~D :idbits ~D :seed #x~5,'0X :ops ~S :im ~D"
                  (/ opbits 8) idbits seed ops imsize)
            (when aliases
              (emit " :also (~{~S~^ ~})" aliases))
            (emit ")~%")))))))

(ns32k)
