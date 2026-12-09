;;;; ea.lisp - the 680x0 effective addresses: the twelve modes, the brief and full extension words, as one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [M68000PM] 2.2, [MC68020UM] 2.2. An operand's location is computed once
;;;; per operand (M-EA, a function per model: its extension words, its
;;;; memory indirect reads), as a LOC, a 34-bit value:
;;;;
;;;;   bits 33-32  0 Dn, 1 An (bits 2-0 the register),
;;;;               2 memory in data space, 3 memory in program space (an
;;;;               immediate in the instruction stream, a PC-relative
;;;;               operand) (bits 31-0 the address)
;;;;
;;;; which (loc-read sz loc) and (loc-write sz loc v) then read and write,
;;;; so that a read-modify-write instruction computes its address once.
;;;; (with-ea (loc field bytes) body) binds LOC for the general operand in
;;;; FIELD (ea: the fields em and er; MOVE's destination dest-ea: dm and
;;;; dr), BYTES the operand's size (1 2 4, or 8 12 for the FPU's).
;;;;
;;;; The modes [M68000PM] table 2-4:
;;;;   0 Dn  1 An  2 (An)  3 (An)+  4 -(An)  5 (d16,An)  6 (d8,An,Xn) / full
;;;;   7.0 (xxx).W  7.1 (xxx).L  7.2 (d16,PC)  7.3 (d8,PC,Xn) / full  7.4 #<data>
;;;; (An)+ and -(An) step by the operand's size, by 2 for a byte through A7
;;;; (the stack stays even) [M68000PM] 2.2.4. The PC of a PC-relative mode is
;;;; the address of its extension word. An immediate is the operand's bytes
;;;; in the instruction stream (a byte the low byte of a word) [M68000PM]
;;;; 2.2.12.
;;;;
;;;; Index (mode 6, 7.3): the extension word's bit 8 chooses [MC68020UM] 2.1:
;;;;   brief  D/A reg W/L scale 0 d8: base + d8 + Xn.W/L * scale. The 68000
;;;;          and 68010 have no scale: they ignore bits 10-8 *(unverified,
;;;;          [M68000PM] 2.2.8 shows them 0)*.
;;;;   full   D/A reg W/L scale 1 BS IS bdsize 0 I/IS (level 2 but the
;;;;          CPU32, :full-ext): a base displacement (null, word, long),
;;;;          base and index suppressible, and memory indirect: pre-indexed
;;;;          ([bd,base,Xn],od) or post-indexed ([bd,base],Xn,od), the outer
;;;;          displacement null, word or long [M68000PM] 2.2.9, 2.2.10, table 2-2.
;;;; The reserved combinations (bdsize 00, bit 3 set, I/IS 100, IS with I/IS
;;;; 1xx) and a full word on a model without one are illegal instructions
;;;; *(unverified: the manual calls them reserved)*. The memory indirect
;;;; pointer is a data read; a PC-relative mode with the PC suppressed is a
;;;; data-space operand *(unverified, [MC68020UM] 2.2 "ZPC")*.

(in-package :isa.m68k)

(defmacro loc-kind (loc) `(bit-field ,loc 32 2))
(defmacro loc-val (loc) `(wrap 32 ,loc))
(defmacro make-loc (kind v) `(logior (ash ,kind 32) (wrap 32 ,v)))

;; the index register of an extension word, scaled: Xn.W sign-extended or Xn.L
(defmacro ext-index (ext &environment env)
  (let ((scaled (env-model-has env :scaled)))
    `(let* ((r (bit-field ,ext 12 3))
            (xn (if (= (bit-at ,ext 15) 1) (reg a r) (reg d r)))
            (x (if (= (bit-at ,ext 11) 1) xn (wrap 32 (sext 16 xn)))))
       ,(if scaled `(wrap 32 (ash x (bit-field ,ext 9 2))) 'x))))

;; the address of an indexed mode from BASE (An, or the PC of its
;; extension word); PCREL 1 for 7.3 -> a LOC
(defm68kfn (index-ea (unsigned-byte 34)) ((base (unsigned-byte 32)) (pcrel (unsigned-byte 1)))
  (let ((ext (next-word)))
    (if (or (= (bit-at ext 8) 0) (not (model-has :full-ext)))
        (if (and (= (bit-at ext 8) 1) (model-has :scaled))
            (progn (raise :illegal) 0)        ; CPU32: no full extension word
            (make-loc (+ 2 pcrel) (+ base (sext 8 (wrap 8 ext)) (ext-index ext))))
        ;; the full extension word
        (let* ((bs (bit-at ext 7)) (is (bit-at ext 6))
               (bdsize (bit-field ext 4 2)) (iis (bit-field ext 0 3)))
          (if (or (= bdsize 0) (= (bit-at ext 3) 1)
                  (and (= is 0) (= iis 4)) (and (= is 1) (>= iis 4)))
              (progn (raise :illegal) 0)
              (let* ((bd (case bdsize (2 (wrap 32 (sext 16 (next-word)))) (3 (next-long)) (t 0)))
                     (b (if (= bs 1) 0 base))
                     (x (if (= is 1) 0 (ext-index ext)))
                     (kind (if (and (= pcrel 1) (= bs 0)) 3 2)))
                (if (= iis 0)
                    (make-loc kind (+ b bd x))
                    ;; memory indirect: the pointer, then the outer displacement
                    (let* ((post (bit-at iis 2))
                           (ptr (rd 32 (wrap 32 (+ b bd (if (= post 1) 0 x)))))
                           (od (case (bit-field iis 0 2) (2 (wrap 32 (sext 16 (next-word)))) (3 (next-long)) (t 0))))
                      (make-loc 2 (+ ptr (if (= post 1) x 0) od))))))))))

;; the location of the operand of mode MODE and register REG, BYTES long -> a LOC
(defm68kfn (ea (unsigned-byte 34)) ((mode (unsigned-byte 3)) (r (unsigned-byte 3)) (bytes (unsigned-byte 8)))
  (let ((step (if (and (= bytes 1) (= r 7)) 2 bytes)))
    (case mode
      (0 (make-loc 0 r))
      (1 (make-loc 1 r))
      (2 (make-loc 2 (reg a r)))
      (3 (let ((x (reg a r)))
           (set-reg a r (wrap 32 (+ x step)))
           (make-loc 2 x)))
      (4 (let ((x (wrap 32 (- (reg a r) step))))
           (set-reg a r x)
           (make-loc 2 x)))
      (5 (make-loc 2 (+ (reg a r) (sext 16 (next-word)))))
      (6 (mcall index-ea (reg a r) 0))
      (t (case r
           (0 (make-loc 2 (sext 16 (next-word))))
           (1 (make-loc 2 (next-long)))
           (2 (let ((pc (m68k-npc cpu))) (make-loc 3 (+ pc (sext 16 (next-word))))))
           (3 (mcall index-ea (m68k-npc cpu) 1))
           (4 (let ((at (m68k-npc cpu)))
                (setf (m68k-npc cpu) (wrap 32 (+ at (max bytes 2))))
                (make-loc 3 (if (= bytes 1) (+ at 1) at))))
           (t (progn (raise :illegal) 0)))))))

;; The LOC of an operand that WITH-EA bound from fields knows them: in mode
;; 0 (Dn) and mode 1 (An) the register is the register field itself
;; ((reg d er), (reg a er)), and the mode is the mode field. Instruction
;; selection then sees a register field in those modes (DEFSPECIFIERS
;; below; src/isel/guest.lisp, the mode fields), as the PDP-11's
;; WITH-OPERAND gives it its ss and dd.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ea-fields (env)
    "the LOCs WITH-EA bound around ENV from fields: ((loc mode-field . register-field) ...)"
    (let ((x (macroexpand-1 '(%ea-fields) env)))
      (if (and (consp x) (eq (car x) 'quote)) (second x) nil))))

(defmacro %ea-fields () ''())

;; LOC's kind (bits 33-32), and the register of a kind 0 or 1
(defmacro loc-kind-of (loc &environment env)
  (let ((f (cdr (assoc loc (ea-fields env)))))
    (if f `(if (< ,(car f) 2) ,(car f) (loc-kind ,loc)) `(loc-kind ,loc))))

(defmacro loc-rn (loc &environment env)
  (let ((f (cdr (assoc loc (ea-fields env)))))
    (if f (cdr f) `(wrap 3 ,loc))))

;; the general operand in FIELD: EA (the fields em and er, mode then
;; register), DEST-EA (MOVE's dm and dr, register then mode), or a 6-bit
;; form, mode then register (ABCD's (logior #o40 ay)). Modes 0 and 1 make
;; no call: their LOC is the register's.
(defmacro with-ea ((loc field bytes) &body body &environment env)
  (case field
    ((ea dest-ea)
     (multiple-value-bind (mode r) (if (eq field 'ea) (values 'em 'er) (values 'dm 'dr))
       `(let ((,loc (if (< ,mode 2) (make-loc ,mode ,r) (mcall ea ,mode ,r ,bytes))))
          (when (>= ,mode 2) (exit-if-raised))
          (macrolet ((%ea-fields () '',(acons loc (cons mode r) (remove loc (ea-fields env) :key #'car))))
            ,@body))))
    (t `(let ((,loc (mcall ea (bit-field ,field 3 3) (bit-field ,field 0 3) ,bytes)))
          (exit-if-raised)
          ,@body))))

;; the SZ-bit value at LOC
(defmacro loc-read (sz loc)
  `(case (loc-kind-of ,loc)
     (0 (wrap ,sz (reg d (loc-rn ,loc))))
     (1 (wrap ,sz (reg a (loc-rn ,loc))))
     (2 (rd ,sz (loc-val ,loc)))
     (t (rd-fc ,sz (loc-val ,loc) (prog-fc)))))

;; write the SZ-bit V at LOC: a data register keeps its other bits, an
;; address register takes 32 bits (the instructions that write An extend
;; first); program space is not writable (the categories exclude it)
(defmacro loc-write (sz loc v)
  `(case (loc-kind-of ,loc)
     (0 (set-reg-ext d (loc-rn ,loc) ,sz ,v :keep))
     (1 (set-reg a (loc-rn ,loc) (wrap 32 ,v)))
     (t (wr ,sz (loc-val ,loc) ,v))))

;; the address of a control mode operand (LEA, PEA, JMP, JSR, MOVEM ...)
(defmacro ea-address (loc) `(loc-val ,loc))
