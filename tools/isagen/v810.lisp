;;;; v810.lisp - generate src/isa/v810/gen/opcodes.lisp from MAME's BSD-3-Clause
;;;;             src/devices/cpu/v810/v810dasm.cpp and v810.cpp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings (isagen.cmake):
;;;;   dasm     path to MAME v810dasm.cpp
;;;;   cpu      path to MAME v810.cpp
;;;;   version  MAME tag string
;;;;
;;;; Parses the primary switch (opc>>10), bit-string switch (0x1F, opc&0x1F),
;;;; Format III Bcond switch ((opc>>9)&0xF), and Format VII FPU/VUE switch
;;;; ((opc2>>10)&0x3F), verifies strict pairwise 32-bit disjointness (zero
;;;; exceptions), and emits defv810enc forms in unified 32-bit MSB-first layout:
;;;;   16-bit instructions (op6 < 0x28): (w0 << 16) with low 16 bits 0
;;;;   32-bit instructions (op6 >= 0x28): (w0 << 16) | w1

(in-package :isagen)

(defun v810-parse-hex (s)
  (let ((tr (trim s)))
    (if (and (>= (length tr) 2) (char= (char tr 0) #\0) (char-equal (char tr 1) #\x))
        (parse-integer tr :start 2 :radix 16)
        (parse-integer tr :radix 10))))

(defun v810-extract-case-lines (text start-marker end-marker)
  "Extract (case-val line-str) pairs for every 'case 0xNN:' line between START-MARKER and END-MARKER."
  (let* ((s (or (search start-marker text) (die "v810: marker ~S not found" start-marker)))
         (e (or (and end-marker (search end-marker text :start2 (+ s (length start-marker))))
                (length text)))
         (slice (subseq text s e))
         (out nil)
         (i 0)
         (n (length slice)))
    (loop while (< i n)
          do (let* ((eol (or (position #\Newline slice :start i) n))
                    (line (subseq slice i eol))
                    (cpos (search "case " line)))
               (when cpos
                 (let ((colon (position #\: line :start (+ cpos 5))))
                   (when colon
                     (let* ((num-str (trim (subseq line (+ cpos 5) colon)))
                            (rest-str (trim (subseq line (1+ colon)))))
                       (when (and (plusp (length num-str))
                                  (digit-char-p (char num-str 0)))
                         (push (list (v810-parse-hex num-str) rest-str line) out))))))
               (setq i (1+ eol))))
    (nreverse out)))

(defun v810-extract-mnem (str)
  "Extract first mnemonic token from util::stream_format(stream,\"MNEM ...\") -> lowercase string or NIL."
  (let ((q1 (position #\" str)))
    (when q1
      (let ((q2 (position #\" str :start (1+ q1))))
        (when q2
          (let* ((inside (trim (subseq str (1+ q1) q2)))
                 (sp (position #\Space inside))
                 (m (if sp (subseq inside 0 sp) inside)))
            (string-downcase m)))))))

(defun v810-bits (val wid)
  (format nil (format nil "~~~D,'0B" wid) (logand val (1- (ash 1 wid)))))

(defun v810-pattern-mask-val (enc)
  "Compute 32-bit (values mask val) from a definsn encoding string."
  (let ((mask 0) (val 0) (bit 31) (n (length enc)) (i 0))
    (loop while (< i n)
          do (loop while (and (< i n) (char= (char enc i) #\Space)) do (incf i))
             (when (< i n)
               (let ((j i))
                 (loop while (and (< j n) (char/= (char enc j) #\Space)) do (incf j))
                 (let* ((tok (subseq enc i j))
                        (colon (position #\: tok)))
                   (if colon
                       (decf bit (parse-integer tok :start (1+ colon)))
                       (dotimes (k (length tok))
                         (let ((c (char tok k)))
                           (setq mask (logior mask (ash 1 bit)))
                           (when (char= c #\1) (setq val (logior val (ash 1 bit))))
                           (decf bit)))))
                 (setq i j))))
    (unless (= bit -1)
      (die "v810: encoding ~S has ~D bits (expected 32)" enc (- 31 bit)))
    (values mask val)))

(defun v810 ()
  (let* ((dasm-path (need-setting "dasm"))
         (cpu-path (need-setting "cpu"))
         (version (need-setting "version"))
         (dasm-text (file-string dasm-path))
         (cpu-text (file-string cpu-path))
         (out nil))
    (flet ((add (sym enc ext mnem len)
             (multiple-value-bind (m v) (v810-pattern-mask-val enc)
               (push (list sym enc ext mnem len m v) out))))

      ;; 1. Verify primary 16-bit Format I/II opcodes (0x00..0x1E) from v810dasm.cpp
      (let ((primary (v810-extract-case-lines dasm-text "switch(opc>>10)" "case 0x1f:")))
        (dolist (row primary)
          (destructuring-bind (op rest-str full-line) row
            (declare (ignore full-line))
            (let ((mnem (v810-extract-mnem rest-str)))
              (unless (or (null mnem) (prefixp "unk" mnem))
                (let ((op6 (v810-bits op 6)))
                  (cond
                    ;; Format I reg-reg (0x00..0x0F except 0x06 JMP)
                    ((and (<= #x00 op #x0F) (/= op #x06))
                     (add mnem (format nil "~A r2:5 r1:5 0000000000000000" op6) ":v810" mnem 2))
                    ((= op #x06) ; JMP [r1]
                     (add "jmp" (format nil "~A 00000 r1:5 0000000000000000" op6) ":v810" "jmp" 2))
                    ;; Format II imm5-reg (0x10..0x15, 0x17)
                    ((member op '(#x10 #x11 #x13))
                     (add (format nil "~A-i" mnem)
                          (format nil "~A r2:5 imm5:5 0000000000000000" op6) ":v810" mnem 2))
                    ((= op #x12) ; SETF cond:4, r2
                     (add "setf" (format nil "~A r2:5 0 cond:4 0000000000000000" op6) ":v810" "setf" 2))
                    ((member op '(#x14 #x15 #x17))
                     (add (format nil "~A-i" mnem)
                          (format nil "~A r2:5 uimm5:5 0000000000000000" op6) ":v810" mnem 2))
                    ((member op '(#x16 #x19 #x1A #x1E)) ; EI, RETI, HALT, DI
                     (add mnem (format nil "~A 0000000000 0000000000000000" op6) ":v810" mnem 2))
                    ((= op #x18) ; TRAP vector:5
                     (add "trap" (format nil "~A 00000 vec5:5 0000000000000000" op6) ":v810" "trap" 2))
                    ((= op #x1C) ; LDSR reg2, regID(r1)
                     (add "ldsr" (format nil "~A r2:5 regid:5 0000000000000000" op6) ":v810" "ldsr" 2))
                    ((= op #x1D) ; STSR regID(r1), reg2
                     (add "stsr" (format nil "~A r2:5 regid:5 0000000000000000" op6) ":v810" "stsr" 2))
                    (t (die "v810: unexpected primary opcode #x~2,'0X (~A)" op mnem)))))))))

      ;; 2. Bit-string sub-opcodes (0x1F, subop in bits 4:0) from v810dasm.cpp
      (let ((bs-cases (v810-extract-case-lines dasm-text "switch(opc&0x1f)" "case 0x20:")))
        (dolist (row bs-cases)
          (destructuring-bind (subop rest-str full-line) row
            (declare (ignore full-line))
            (let ((mnem (v810-extract-mnem rest-str)))
              (unless (or (null mnem) (prefixp "unk" mnem))
                (add mnem
                     (format nil "011111 00000 ~A 0000000000000000" (v810-bits subop 5))
                     ":v810" mnem 2))))))

      ;; 3. Format III conditional branches (0x20..0x27, cond in bits 12:9, disp9 in bits 8:0)
      (let ((b-cases (v810-extract-case-lines dasm-text "switch( (opc>>9) &0xf)" "case 0x28:")))
        (unless (= (length b-cases) 16)
          (die "v810: expected 16 Bcond cases, got ~D" (length b-cases)))
        (dolist (row b-cases)
          (destructuring-bind (cond4 rest-str full-line) row
            (declare (ignore full-line))
            (let ((mnem (v810-extract-mnem rest-str)))
              (if (string= mnem "nop")
                  (add "nop" (format nil "100 ~A disp9:9 0000000000000000" (v810-bits cond4 4))
                       ":v810" "nop" 2)
                  (add mnem (format nil "100 ~A disp9:9 0000000000000000" (v810-bits cond4 4))
                       ":v810" mnem 2))))))

      ;; 4. Format IV/V/VI 32-bit instructions (0x28..0x3D, 0x3F) from v810dasm.cpp
      (let ((wide-cases (v810-extract-case-lines dasm-text "case 0x28:" "case 0x3e:")))
        (dolist (row wide-cases)
          (destructuring-bind (op rest-str full-line) row
            (declare (ignore full-line))
            (let ((mnem (v810-extract-mnem rest-str)))
              (unless (or (null mnem) (prefixp "unk" mnem))
                (let ((op6 (v810-bits op 6)))
                  (cond
                    ((member op '(#x2A #x2B)) ; JR / JAL: disp26
                     (add mnem (format nil "~A disp26:26" op6) ":v810" mnem 4))
                    ((member op '(#x28 #x29)) ; MOVEA / ADDI: signed imm16
                     (add mnem (format nil "~A r2:5 r1:5 imm16:16" op6) ":v810" mnem 4))
                    ((member op '(#x2C #x2D #x2E #x2F)) ; ORI / ANDI / XORI / MOVHI: unsigned uimm16
                     (add mnem (format nil "~A r2:5 r1:5 uimm16:16" op6) ":v810" mnem 4))
                    (t ; Loads/Stores/IN/OUT/CAXI: disp16[r1], r2
                     (add mnem (format nil "~A r2:5 r1:5 disp16:16" op6) ":v810" mnem 4)))))))))
      ;; And 0x3F OUTW after 0x3E
      (let ((tail-cases (v810-extract-case-lines dasm-text "case 0x3f:" "default :")))
        (dolist (row tail-cases)
          (destructuring-bind (op rest-str full-line) row
            (declare (ignore full-line))
            (let ((mnem (v810-extract-mnem rest-str)))
              (when (and (= op #x3F) mnem)
                (add mnem "111111 r2:5 r1:5 disp16:16" ":v810" mnem 4))))))

      ;; 5. Format VII FPU sub-opcodes (0x3E, subop in opc2[15:10]) from v810dasm.cpp
      (let ((fp-cases (v810-extract-case-lines dasm-text "switch((opc2&0xfc00)>>10)" "case 0x3f:")))
        (dolist (row fp-cases)
          (destructuring-bind (subop rest-str full-line) row
            (declare (ignore full-line))
            (let ((mnem (v810-extract-mnem rest-str)))
              (unless (or (null mnem) (prefixp "unk" mnem))
                (let ((sym (substitute #\- #\. mnem)))
                  (add sym
                       (format nil "111110 r2:5 r1:5 ~A 0000000000" (v810-bits subop 6))
                       ":v810" mnem 4)))))))

      ;; 6. VUE extended sub-opcodes under 0x3E (XB=0x08, XH=0x09, REV=0x0A, MPYHW=0x0C) from v810.cpp
      (let ((vue-cases (v810-extract-case-lines cpu-text "switch(op_type)" "default:")))
        (dolist (spec '((#x08 "xb"    "opXB")
                        (#x09 "xh"    "opXH")
                        (#x0A "rev"   "REV")
                        (#x0C "mpyhw" "opMPYHW")))
          (destructuring-bind (subop name marker) spec
            (unless (find-if (lambda (r) (and (= (first r) subop) (search marker (third r)))) vue-cases)
              (die "v810: VUE subop #x~2,'0X (~A) not witnessed in v810.cpp" subop name))
            (add name
                 (format nil "111110 r2:5 r1:5 ~A 0000000000" (v810-bits subop 6))
                 ":vue" name 4)))))

    ;; Strict pairwise 32-bit disjointness check (zero exceptions!)
    (setq out (nreverse out))
    (let ((vec (coerce out 'vector)))
      (dotimes (i (length vec))
        (loop for j from (1+ i) below (length vec)
              do (destructuring-bind (s1 e1 x1 m1 l1 k1 v1) (aref vec i)
                   (declare (ignore e1 x1 m1 l1))
                   (destructuring-bind (s2 e2 x2 m2 l2 k2 v2) (aref vec j)
                     (declare (ignore e2 x2 m2 l2))
                     (let ((cm (logand k1 k2)))
                       (when (= (logand v1 cm) (logand v2 cm))
                         (die "v810: overlapping encodings ~A (~8,'0X/~8,'0X) and ~A (~8,'0X/~8,'0X)"
                              s1 k1 v1 s2 k2 v2))))))))

    (emit-line ";;;; opcodes.lisp - NEC V810 / VUE instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit ";;;; GENERATED by tools/isagen (v810.lisp) from MAME ~A,~%" version)
    (emit-line ";;;; src/devices/cpu/v810/v810dasm.cpp and v810.cpp (BSD-3-Clause) [MAME-V810].")
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target v810-regen")
    (emit-line ";;;; (src/isa/v810/README.md).")
    (emit-line)
    (emit-line "(in-package :isa.v810)")
    (emit-line)
    (dolist (r out)
      (destructuring-bind (sym enc ext mnem len mask val) r
        (declare (ignore mask val))
        (emit-line (format nil "(defv810enc ~A ~S :ext ~A :mnem ~S :len ~D)" sym enc ext mnem len))))))

(v810)
