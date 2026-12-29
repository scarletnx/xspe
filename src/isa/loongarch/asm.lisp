;;;; asm.lisp - LoongArch disassembler and assembler driven by generated metadata.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(defun la-disasm (word)
  "Disassemble one 32-bit LoongArch instruction WORD to a readable string."
  (declare (type (unsigned-byte 32) word))
  (isa-listing 'loongarch word))

(defun la-disasm-all (words)
  "Disassemble a list of 32-bit LoongArch instruction words."
  (mapcar #'la-disasm words))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun la-parse-reg-or-int (tok)
    "Parse a LoongArch register ($rN, rN, $zero, $ra, $sp, $a0..$a7, $t0..$t8,
     $s0..$s8, $fp, $fN, fN, $vrN, $xrN, $fccN, $fcsrN) or integer literal."
    (let* ((s (string-downcase (string-trim '(#\Space #\Tab #\, #\$) tok)))
           (abi '(("zero" . 0) ("ra" . 1) ("tp" . 2) ("sp" . 3)
                  ("a0" . 4) ("a1" . 5) ("a2" . 6) ("a3" . 7)
                  ("a4" . 8) ("a5" . 9) ("a6" . 10) ("a7" . 11)
                  ("t0" . 12) ("t1" . 13) ("t2" . 14) ("t3" . 15)
                  ("t4" . 16) ("t5" . 17) ("t6" . 18) ("t7" . 19) ("t8" . 20)
                  ("fp" . 22)
                  ("s0" . 23) ("s1" . 24) ("s2" . 25) ("s3" . 26)
                  ("s4" . 27) ("s5" . 28) ("s6" . 29) ("s7" . 30) ("s8" . 31)))
           (hit (assoc s abi :test #'string=)))
      (cond
        (hit (cdr hit))
        ((and (>= (length s) 5) (string= (subseq s 0 4) "fcsr"))
         (parse-integer s :start 4))
        ((and (>= (length s) 4) (string= (subseq s 0 3) "fcc"))
         (parse-integer s :start 3))
        ((and (>= (length s) 3) (member (subseq s 0 2) '("vr" "xr") :test #'string=))
         (parse-integer s :start 2))
        ((and (>= (length s) 2) (or (char= (char s 0) #\r) (char= (char s 0) #\f))
              (digit-char-p (char s 1)))
         (parse-integer s :start 1))
        ((and (>= (length s) 3) (string= (subseq s 0 2) "0x"))
         (parse-integer s :start 2 :radix 16))
        ((and (>= (length s) 4) (string= (subseq s 0 3) "-0x"))
         (- (parse-integer s :start 3 :radix 16)))
        (t (parse-integer s)))))

  (defun la-split-tokens (line)
    (let ((out nil) (i 0) (n (length line)))
      (loop while (< i n) do
        (loop while (and (< i n) (member (char line i) '(#\Space #\Tab #\,))) do (incf i))
        (when (and (< i n) (char= (char line i) #\#)) (return))
        (let ((start i))
          (loop while (and (< i n) (not (member (char line i) '(#\Space #\Tab #\, #\#)))) do (incf i))
          (when (> i start) (push (subseq line start i) out))))
      (nreverse out))))

(defun la-asm (line)
  "Assemble a single LoongArch instruction line (e.g. \"add.w $r4, $r5, $r6\")
   to its 32-bit encoding using the generated gen/opcodes.lisp field metadata."
  (let* ((toks (la-split-tokens line))
         (mnem (string-upcase (first toks)))
         (sym (find-symbol mnem :isa.loongarch))
         (insn (and sym (find-insn 'loongarch sym)))
         (args (and sym (la-args sym)))
         (imms (and sym (la-imms sym)))
         (vals (mapcar #'la-parse-reg-or-int (rest toks)))
         (plist nil))
    (unless insn
      (error "LA-ASM: unknown LoongArch instruction ~S" line))
    (loop for arg in args
          for val in vals
          for ispec = (assoc arg imms)
          do (if (and ispec (not (member :const (rest ispec))))
                 (let* ((shl (getf (rest ispec) :shl 0))
                        (bias (getf (rest ispec) :bias 0))
                        (parts (getf (rest ispec) :parts))
                        (stored (- (ash val (- shl)) bias))
                        (total (reduce #'+ parts :key #'second))
                        (shift total))
                   (dolist (p parts)
                     (decf shift (second p))
                     (push (ldb (byte (second p) shift) stored) plist)
                     (push (intern (symbol-name (first p)) :keyword) plist)))
                 (unless (and ispec (member :const (rest ispec)))
                   (push val plist)
                   (push (intern (symbol-name arg) :keyword) plist))))
    (apply #'isa-encode 'loongarch sym plist)))

(defun la-asm-all (lines)
  "Assemble a list of LoongArch instruction strings into 32-bit words."
  (mapcar #'la-asm lines))
