;;;; rv64.lisp - riscv-opcodes (+ QEMU insn32.decode for RV128) as src/isa/rv64/gen/*.lisp (was tools/rvgen)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (a riscv-opcodes checkout), version (its commit), exts (the extension files to read, in order,
;;;; apart by commas). Optional: qemudecode (QEMU's target/riscv/insn32.decode for rv128_i/rv128_m), qemuver.
;;;; It reads dir/arg_lut.csv (each operand field: its name, its most and least significant
;;;; bit) and dir/extensions/<ext> for each ext, and writes one (defrvenc NAME "ENCODING" :ext :EXT) for each
;;;; instruction. ENCODING is the instruction word MSB first in the notation of definsn (src/core/isa.lisp): runs
;;;; of 0 and 1 for fixed bits, as the source line groups them, and name:width for an operand field.
;;;;
;;;; An extension file's lines are "name arg... hi..lo=value bit=value ...". It skips "$pseudo_op" lines (aliases
;;;; of a real instruction, except rv32_i's canonical 5-bit shamtw slli/srli/srai), "$import" lines and comments.
;;;; Each bit of the 32-bit word must be set exactly once.
;;;; The output depends only on the input, so a rerun gives identical bytes.

(in-package :isagen)

(defun rv-args (dir)
  "the operand fields of arg_lut.csv: a hash table of name -> (msb . lsb)"
  (let ((tab (make-hash-table :test #'equal)))
    (dolist (line (file-lines (format nil "~A/arg_lut.csv" dir)) tab)
      ;; "name", msb, lsb
      (let ((parts (split line ",")))
        (when (= (length parts) 3)
          (let ((name (trim (first parts))))
            (when (and (> (length name) 1) (char= (char name 0) #\") (char= (char name (1- (length name))) #\"))
              (let ((name (subseq name 1 (1- (length name))))
                    (msb (parse-integer (trim (second parts)) :junk-allowed t))
                    (lsb (parse-integer (trim (third parts)) :junk-allowed t)))
                (when (and msb lsb)
                  (when (or (< msb lsb) (> msb 31) (< lsb 0))
                    (die "arg_lut.csv: bad field ~A ~D ~D" name msb lsb))
                  (setf (gethash name tab) (cons msb lsb)))))))))))

(defun rv-insn (args ext line ctx seen)
  "the defrvenc of the instruction LINE"
  ;; each bit: (:fixed value token) or (:field name), NIL unset
  (let* ((toks (split line (coerce '(#\Space #\Tab) 'string)))
         (name (first toks))
         (bits (make-array 32 :initial-element nil)))
    (loop for tok in (rest toks) for k from 0
          do (let ((eq (position #\= tok)))
               (if eq
                   (let* ((range (subseq tok 0 eq))
                          (dots (search ".." range))
                          (hi (c-integer (if dots (subseq range 0 dots) range) ctx))
                          (lo (if dots (c-integer (subseq range (+ dots 2)) ctx) hi))
                          (v (c-integer (subseq tok (1+ eq)) ctx)))
                     (when (or (< hi lo) (> hi 31) (< lo 0) (and (< (- hi lo) 31) (/= 0 (ash v (- (1+ (- hi lo)))))))
                       (die "~A: ~A: bad range ~D..~D=~D" ctx name hi lo v))
                     (loop for i from lo to hi
                           do (when (aref bits i) (die "~A: ~A: bit ~D set twice" ctx name i))
                              (setf (aref bits i) (list :fixed (ldb (byte 1 (- i lo)) v) k))))
                   (let ((f (gethash tok args)))
                     (unless f (die "~A: ~A: unknown field ~A" ctx name tok))
                     (loop for i from (cdr f) to (car f)
                           do (when (aref bits i) (die "~A: ~A: bit ~D set twice" ctx name i))
                              (setf (aref bits i) (list :field tok)))))))
    (dotimes (i 32)
      (unless (aref bits i) (die "~A: ~A: bit ~D is not set" ctx name i)))
    (when (gethash name seen) (die "~A: ~A: defined twice" ctx name))
    (setf (gethash name seen) t)
    (emit "(defrvenc ~A \"" (string-downcase name))
    (let ((i 31))
      (loop while (>= i 0)
            do (unless (= i 31) (emit " "))
               (let ((b (aref bits i)))
                 (if (eq (first b) :field)
                     (let ((f (gethash (second b) args)))
                       (emit "~A:~D" (second b) (1+ (- (car f) (cdr f))))
                       (setq i (1- (cdr f))))
                     (let ((tk (third b)))
                       (loop while (and (>= i 0) (eq (first (aref bits i)) :fixed) (= (third (aref bits i)) tk))
                             do (emit "~D" (second (aref bits i)))
                                (decf i)))))))
    (emit "\" :ext :~A)~%" (substitute #\- #\_ (string-downcase ext)))))

(defun rv-qemu-decode-rv128 (path section-marker ext seen)
  "Parse RV128 instructions from QEMU target/riscv/insn32.decode under SECTION-MARKER."
  (let ((in-sec nil) (in-shift-sec (string= ext "rv128_i"))
        (lines (file-lines path)))
    ;; For rv128_i, also emit the 7-bit shamt slli/srli/srai from QEMU's @sh lines.
    (when in-shift-sec
      (dolist (line lines)
        (let* ((tr (trim line))
               (toks (split tr (coerce '(#\Space #\Tab) 'string))))
          (when (and (>= (length toks) 2)
                     (member (first toks) '("slli" "srli" "srai") :test #'string=)
                     (member "@sh" toks :test #'string=))
            (let* ((name (first toks))
                   (pat (apply #'concatenate 'string
                               (loop for tk in (rest toks)
                                     while (not (char= (char tk 0) #\@))
                                     collect tk))))
              (unless (= (length pat) 32)
                (die "insn32.decode: ~A: bad 32-bit pattern ~S" name pat))
              (when (gethash name seen) (die "insn32.decode: ~A: defined twice" name))
              (setf (gethash name seen) t)
              (emit "(defrvenc ~A \"~A shamtq:7 rs1:5 ~A rd:5 ~A ~A\" :ext :~A)~%"
                    name (subseq pat 0 5) (subseq pat 17 20) (subseq pat 25 30) (subseq pat 30 32)
                    (substitute #\- #\_ (string-downcase ext))))))))
    (dolist (line lines)
      (let ((tr (trim line)))
        (cond
          ((search section-marker tr) (setq in-sec t))
          ((and in-sec (> (length tr) 4) (prefixp "# ***" tr) (not (search "RVI128" tr))
                (not (search "Catches" tr)) (not (search "Zicbo" tr)))
           (setq in-sec nil))
          ((and in-sec (> (length tr) 0) (not (find (char tr 0) "#{}[]")))
           (let* ((toks (split tr (coerce '(#\Space #\Tab) 'string)))
                  (name (first toks))
                  (fmt (car (last toks))))
             (when (and (not (string= name "illegal"))
                        (not (prefixp "cbo_" name))
                        (char= (char fmt 0) #\@))
               (let ((pat (apply #'concatenate 'string
                                 (loop for tk in (rest toks)
                                       while (not (char= (char tk 0) #\@))
                                       collect tk))))
                 (unless (= (length pat) 32)
                   (die "insn32.decode: ~A: bad 32-bit pattern ~S" name pat))
                 (when (gethash name seen) (die "insn32.decode: ~A: defined twice" name))
                 (setf (gethash name seen) t)
                 (let ((enc
                         (cond
                           ((string= fmt "@i")
                            (format nil "imm12:12 rs1:5 ~A rd:5 ~A ~A"
                                    (subseq pat 17 20) (subseq pat 25 30) (subseq pat 30 32)))
                           ((string= fmt "@s")
                            (format nil "imm12hi:7 rs2:5 rs1:5 ~A imm12lo:5 ~A ~A"
                                    (subseq pat 17 20) (subseq pat 25 30) (subseq pat 30 32)))
                           ((string= fmt "@sh6")
                            (format nil "~A shamtd:6 rs1:5 ~A rd:5 ~A ~A"
                                    (subseq pat 0 6) (subseq pat 17 20) (subseq pat 25 30) (subseq pat 30 32)))
                           ((string= fmt "@r")
                            (format nil "~A rs2:5 rs1:5 ~A rd:5 ~A ~A"
                                    (subseq pat 0 7) (subseq pat 17 20) (subseq pat 25 30) (subseq pat 30 32)))
                           (t (die "insn32.decode: ~A: unhandled format ~A" name fmt)))))
                   (emit "(defrvenc ~A ~S :ext :~A)~%"
                         name enc (substitute #\- #\_ (string-downcase ext)))))))))))))

(defun rv-extension (args dir ext seen &key qemudecode skip-shifts)
  (emit "~%;;; ~A~%~%" ext)
  (cond
    ((string= ext "rv128_i")
     (rv-qemu-decode-rv128 qemudecode "# *** RV128I Base Instruction Set" ext seen))
    ((string= ext "rv128_m")
     (rv-qemu-decode-rv128 qemudecode "# *** RV128M Standard Extension" ext seen))
    (t
     (let ((path (format nil "~A/extensions/~A" dir ext)) (n 0))
       (dolist (line (file-lines path))
         (incf n)
         (let ((p (string-left-trim '(#\Space #\Tab) line)))
           (cond
             ((and (string= ext "rv32_i") (prefixp "$pseudo_op " p))
              (let ((toks (split p (coerce '(#\Space #\Tab) 'string))))
                (when (and (>= (length toks) 4)
                           (member (third toks) '("slli" "srli" "srai") :test #'string=))
                  (let ((rest-line (format nil "~{~A~^ ~}" (cddr toks))))
                    (rv-insn args ext rest-line (format nil "~A:~D" path n) seen)))))
             ((or (zerop (length p)) (find (char p 0) "#$")))
             (t
              (let ((first-tok (first (split p (coerce '(#\Space #\Tab) 'string)))))
                (unless (and skip-shifts
                             (member first-tok '("slli" "srli" "srai") :test #'string=))
                  (rv-insn args ext p (format nil "~A:~D" path n) seen)))))))))))

(defun rv64 ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (exts (split (need-setting "exts") ","))
         (qemudecode (setting "qemudecode"))
         (qemuver (setting "qemuver"))
         (target (or (setting "target") "rv64-regen"))
         (has-rv128 (not (null (member "rv128_i" exts :test #'string=))))
         (args (rv-args dir))
         (seen (make-hash-table :test #'equal)))
    (emit-line ";;;; opcodes.lisp - RISC-V instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit-line ";;;; GENERATED by tools/isagen (rv64.lisp) from riscv-opcodes (github.com/riscv/riscv-opcodes,")
    (emit ";;;; BSD-3-Clause) commit ~A:~%" version)
    (emit ";;;; arg_lut.csv and, in this order, extensions/~{~A~^ ~}.~%" exts)
    (when qemudecode
      (emit ";;;; RV128I/RV128M additions from QEMU ~A target/riscv/insn32.decode [QEMU].~%" (or qemuver "unknown")))
    (emit ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target ~A~%" target)
    (emit-line ";;;; (src/isa/rv64/README.md). Pseudo-instructions are left out.")
    (emit-line)
    (emit-line "(in-package :isa.rv64)")
    (dolist (ext exts)
      (rv-extension args dir ext seen
                    :qemudecode qemudecode
                    :skip-shifts (and has-rv128 (string= ext "rv64_i"))))))

(rv64)
