;;;; microblaze.lisp - MicroBlaze opcode table from QEMU's target/microblaze/insns.decode
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (QEMU's target/microblaze/insns.decode, LGPL-2.1-or-later [QEMU]),
;;;; version (QEMU commit). Reads the decodetree format declarations (@...) and
;;;; instruction patterns and writes one
;;;;
;;;;   (defmbenc add "000000 rd:5 ra:5 rb:5 00000000000" :ext :base)
;;;;
;;;; per canonical 32-bit instruction in definsn notation (MSB first).
;;;;
;;;; QEMU's special-case `zero` (0x00000000, a sub-pattern of `add r0, r0, r0`) is
;;;; omitted so `add` owns the full `000000` encoding. The two `wdic` cache lines
;;;; are emitted as `wdc` and `wic` after their comments.
;;;;
;;;; The output depends only on insns.decode, so a rerun gives identical bytes.

(in-package :isagen)

(defun mb-strip-comment (line)
  (let ((p (position #\# line)))
    (if p (values (trim (subseq line 0 p)) (trim (subseq line (1+ p))))
        (values (trim line) ""))))

(defun mb-parse-pattern (tokens)
  "parse decodetree bit/field tokens into a 32-element vector of char (#\\0 #\\1 #\\. #\\-) or (name width msb)"
  (let ((bits (make-array 32 :initial-element nil))
        (pos 31))
    (dolist (tok tokens)
      (let ((colon (position #\: tok)))
        (if colon
            (let* ((name (subseq tok 0 colon))
                   (wstr (subseq tok (1+ colon)))
                   (w (parse-integer wstr :start (if (and (plusp (length wstr)) (char= (char wstr 0) #\s)) 1 0))))
              (when (< (- pos (1- w)) 0) (die "microblaze pattern overflow on ~A" tok))
              (let ((desc (list name w pos)))
                (dotimes (k w)
                  (setf (aref bits (- pos k)) desc)))
              (decf pos w))
            (loop for c across tok
                  do (when (< pos 0) (die "microblaze pattern overflow on ~A" tok))
                     (unless (find c "01.-") (die "microblaze bad pattern char ~C in ~A" c tok))
                     (setf (aref bits pos) c)
                     (decf pos)))))
    (unless (= pos -1)
      (die "microblaze pattern has ~D bits, expected 32: ~S" (- 31 pos) tokens))
    bits))

(defun mb-format-fields (fmt-name)
  "named operand fields of QEMU decodetree format FMT-NAME (MSB -> LSB)"
  (cond
    ((string= fmt-name "@typea")    '(("rd" 25 5) ("ra" 20 5) ("rb" 15 5)))
    ((string= fmt-name "@typea0")   '(("rd" 25 5) ("ra" 20 5)))
    ((string= fmt-name "@typea_br") '(("rd" 25 5) ("rb" 15 5)))
    ((string= fmt-name "@typea_bc") '(("ra" 20 5) ("rb" 15 5)))
    ((string= fmt-name "@typeb")    '(("rd" 25 5) ("ra" 20 5) ("imm" 15 16)))
    ((string= fmt-name "@typeb_bs") '(("rd" 25 5) ("ra" 20 5) ("imm" 4 5)))
    ((string= fmt-name "@typeb_br") '(("rd" 25 5) ("imm" 15 16)))
    ((string= fmt-name "@typeb_bc") '(("ra" 20 5) ("imm" 15 16)))
    ((string= fmt-name "@typeb_ie") '(("rd" 25 5) ("ra" 20 5) ("immw" 10 5) ("imms" 4 5)))
    ((string= fmt-name "@type_msr") '(("rd" 25 5) ("imm" 14 15)))
    (t (die "unknown MicroBlaze decodetree format ~A" fmt-name))))

(defun mb-apply-format (bits fmt-name)
  "overlay FMT-NAME's operand fields onto the '.' positions of BITS"
  (dolist (f (mb-format-fields fmt-name))
    (destructuring-bind (name msb w) f
      (let ((desc (list name w msb)))
        (dotimes (k w)
          (let* ((b (- msb k)) (cur (aref bits b)))
            (unless (eql cur #\.)
              (die "format ~A field ~A bit ~D collides with ~S" fmt-name name b cur))
            (setf (aref bits b) desc))))))
  bits)

(defun mb-bits->encoding (name bits)
  "render 32-element BITS vector as a definsn MSB-first encoding string"
  (with-output-to-string (o)
    (let ((b 31) (first t))
      (loop while (>= b 0)
            do (let ((cur (aref bits b)))
                 (unless first (write-char #\Space o))
                 (setq first nil)
                 (cond
                   ((characterp cur)
                    (when (char= cur #\.) (die "~A: undecoded '.' at bit ~D" name b))
                    (loop while (and (>= b 0) (characterp (aref bits b)) (char/= (aref bits b) #\.))
                          do (write-char (aref bits b) o) (decf b)))
                   ((consp cur)
                    (destructuring-bind (fname w msb) cur
                      (unless (= b msb) (die "~A: misaligned field ~A at bit ~D" name fname b))
                      (format o "~A:~D" fname w)
                      (decf b w)))
                   (t (die "~A: empty bit ~D" name b))))))))

(defun mb-ext-of (name)
  (cond
    ((member name '("bsrl" "bsra" "bsll" "bsrli" "bsrai" "bslli" "bsefi" "bsifi") :test #'string=) ":barrel")
    ((member name '("mul" "mulh" "mulhu" "mulhsu" "muli") :test #'string=) ":mul")
    ((member name '("idiv" "idivu") :test #'string=) ":div")
    ((member name '("pcmpbf" "pcmpeq" "pcmpne" "clz") :test #'string=) ":pcmp")
    ((member name '("swapb" "swaph" "lbur" "lhur" "lwr" "sbr" "shr" "swr") :test #'string=) ":rev")
    ((or (prefixp "f" name) (string= name "frsub")) ":fpu")
    (t ":base")))

(defun mb-delay-p (name)
  (or (and (> (length name) 2) (prefixp "b" name) (char= (char name (1- (length name))) #\d))
      (member name '("rtbd" "rtid" "rted" "rtsd") :test #'string=)))

(defun microblaze ()
  (let* ((path (need-setting "in"))
         (version (need-setting "version"))
         (lines (file-lines path))
         (out nil))
    (dolist (raw lines)
      (multiple-value-bind (line comment) (mb-strip-comment raw)
        (when (and (plusp (length line))
                   (not (find (char line 0) "%&@{}")))
          (let* ((toks (split line (format nil " ~C" #\Tab)))
                 (name (first toks))
                 (rest (rest toks)))
            (unless (string= name "zero")
              (let ((fmt nil) (pat-toks nil))
                (dolist (tk rest)
                  (cond ((char= (char tk 0) #\@) (setq fmt tk))
                        ((char= (char tk 0) #\&) nil)
                        ((position #\= tk) nil)
                        (t (push tk pat-toks))))
                (setq pat-toks (nreverse pat-toks))
                (let ((bits (mb-parse-pattern pat-toks)))
                  (when fmt (mb-apply-format bits fmt))
                  (let* ((cname (if (string= name "wdic")
                                    (if (string= comment "wic") "wic" "wdc")
                                    (substitute #\- #\_ name)))
                         (enc (mb-bits->encoding cname bits)))
                    (push (list cname enc (mb-ext-of cname) (mb-delay-p cname)) out)))))))))
    (setq out (nreverse out))
    (emit-line ";;;; opcodes.lisp - MicroBlaze instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (microblaze.lisp) from QEMU ~A,~%" version)
    (emit-line ";;;; target/microblaze/insns.decode (LGPL-2.1-or-later) [QEMU].")
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target microblaze-regen")
    (emit-line ";;;; (src/isa/microblaze/README.md).")
    (emit-line)
    (emit-line "(in-package :isa.microblaze)")
    (emit-line)
    (dolist (r out)
      (destructuring-bind (name enc ext delay) r
        (emit "(defmbenc ~A ~S :ext ~A" name enc ext)
        (when delay (emit " :delay t"))
        (emit-line ")")))))

(microblaze)
