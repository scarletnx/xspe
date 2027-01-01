;;;; known_eval.lisp - guest-neutral DEFINSN constant-fold & Pass-1 define-rec-known tests
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun find-isa-insn (isa-name sym-name)
  (let ((i (find sym-name (core:isa-insn-list isa-name)
                 :key (lambda (x) (symbol-name (core:insn-name x)))
                 :test #'string=)))
    (unless i (error "known_eval: missing ~A in ~A" sym-name isa-name))
    i))

(defun test-ppc-known ()
  ;; Pure PPC integer/shift/rotate/count instructions (rc=0) must derive fold expressions
  (dolist (nm '("ADDI" "ADDIS" "ORI" "ORIS" "XORI" "XORIS"
                "ADD" "SUBF" "OR" "AND" "ANDC" "XOR" "NEG"
                "RLWINM" "RLDICR" "RLDICL" "RLDIMI" "CNTLZD" "CNTLZW"))
    (let* ((i (find-isa-insn 'isa.ppc::ppu nm))
           (has-rc (find "RC" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
           (has-oe (find "OE" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
           (assume (append (when has-rc (list (cons (first has-rc) 0)))
                           (when has-oe (list (cons (first has-oe) 0))))))
      (multiple-value-bind (rd regs expr gw wz)
          (rec-known-insn-expr i :assume assume)
        (declare (ignore regs wz))
        (unless (and rd expr (= gw 64))
          (error "known_eval: expected PPC ~A to fold (rd=~S gw=~S)" nm rd gw)))))
  ;; Flag-writing and memory instructions must NOT fold
  (dolist (nm '("ADDIC." "LWZ" "STW" "LD" "STD"))
    (let ((i (find-isa-insn 'isa.ppc::ppu nm)))
      (when (rec-known-insn-expr i)
        (error "known_eval: PPC ~A must not fold" nm))))
  ;; rc=1 variant writes CR0 and must NOT fold
  (let* ((i (find-isa-insn 'isa.ppc::ppu "ADD"))
         (rc (first (find "RC" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))))
    (when (rec-known-insn-expr i :assume (list (cons rc 1)))
      (error "known_eval: PPC ADD (rc=1) must not fold")))
  (format t "ppc-known: OK~%"))

(defun test-a64-known ()
  ;; Pure A64 constant builders and shifted-register ALU must fold
  (dolist (nm '("MOVZ-64" "MOVN-64" "MOVK-64" "ADRP" "ADR"
                "ADD-ADDSUB-IMM-64" "SUB-ADDSUB-IMM-64"
                "ORR-LOG-SHIFT-64" "AND-LOG-SHIFT-64" "EOR-LOG-SHIFT-64"))
    (let ((i (find-isa-insn 'isa.a64::a64 nm)))
      (multiple-value-bind (rd regs expr gw wz)
          (rec-known-insn-expr i :pc-var 'isel::pc)
        (declare (ignore regs wz))
        (unless (and rd expr (= gw 64))
          (error "known_eval: expected A64 ~A to fold (rd=~S gw=~S)" nm rd gw)))))
  ;; Post-index load to XZR (rt=31) touches memory in unassumed semantics and must NEVER fold
  (let* ((i (find-isa-insn 'isa.a64::a64 "LDR-64-POST"))
         (rt (first (find "RT" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))))
    (when (rec-known-insn-expr i :pc-var 'isel::pc)
      (error "known_eval: A64 LDR-64-POST must not fold"))
    (when (rec-known-insn-expr i :assume (list (cons rt 31)) :pc-var 'isel::pc)
      (error "known_eval: A64 LDR-64-POST (rt=31) must not fold")))
  (format t "a64-known: OK~%"))

;; Pass-1 define-rec-known test on MIPS (R3000A): verify forward fold, $zero, invalidation, and jump target
(define-rec-known testmips :isa 'isa.mips:r3000a :decode isa.mips::r3000a-decode
  :zero-reg 0 :pc-width 32
  :jump-target-fn #'isel::mips-jump-target)

(defun test-mips-pass1 ()
  (flet ((enc-i (op rs rt imm)
           (logior (ash op 26) (ash rs 21) (ash rt 16) (logand imm #xFFFF)))
         (enc-r (rs rt rd sh fn)
           (logior (ash rs 21) (ash rt 16) (ash rd 11) (ash sh 6) fn)))
    (testmips-fold-begin)
    ;; $zero is known 0
    (assert (logbitp 0 *rec-kn*))
    (assert (= (aref *rec-kv* 0) 0))
    ;; lui $t0(8), 0x8005 -> 0x80050000
    (testmips-fold (enc-i 15 0 8 #x8005))
    (assert (logbitp 8 *rec-kn*))
    (assert (= (aref *rec-kv* 8) #x80050000))
    ;; ori $t0(8), $t0(8), 0x1234 -> 0x80051234
    (testmips-fold (enc-i 13 8 8 #x1234))
    (assert (= (aref *rec-kv* 8) #x80051234))
    ;; addiu $t1(9), $t0(8), 0x10 -> 0x80051244
    (testmips-fold (enc-i 9 8 9 #x10))
    (assert (= (aref *rec-kv* 9) #x80051244))
    ;; jr $t1(9) target resolves via testmips-fold-jump
    (assert (= (testmips-fold-jump (enc-r 9 0 0 0 8) #x80010000) #x80051244))
    ;; Writing $zero via ori $zero, $t0, 0x77 keeps $zero == 0
    (testmips-fold (enc-i 13 8 0 #x77))
    (assert (and (logbitp 0 *rec-kn*) (= (aref *rec-kv* 0) 0)))
    ;; mflo $t0(8) writes ONLY $t0 (from unknown LO), keeping $t1 known
    (testmips-fold (enc-r 0 0 8 0 18))
    (assert (not (logbitp 8 *rec-kn*)))
    (assert (and (logbitp 9 *rec-kn*) (= (aref *rec-kv* 9) #x80051244)))
    ;; jr $t0(8) is now unknown (+rec-no-jump+) while jr $t1(9) still resolves
    (assert (= (testmips-fold-jump (enc-r 8 0 0 0 8) #x80010000) +rec-no-jump+))
    (assert (= (testmips-fold-jump (enc-r 9 0 0 0 8) #x80010000) #x80051244))
    ;; lw $t0(8), 0($t1) on R3000A (load-delay slot) conservatively clears unknown GPRs while keeping $zero == 0
    (testmips-fold (enc-i 35 9 8 0))
    (assert (not (logbitp 8 *rec-kn*)))
    (assert (and (logbitp 0 *rec-kn*) (= (aref *rec-kv* 0) 0))))
  (format t "mips-pass1: OK~%"))

(define-rec-known testa64 :isa 'isa.a64::a64 :decode isa.a64::a64-decode :pc-width 64)

(defun test-a64-pass1-xzr ()
  ;; Verify define-rec-known honors wz (write-z = 31) on conditional-zero/SP guests:
  ;; MOVZ X8, #0x1234 -> X8 = #x1234; ADD SP, X8, #0x10 -> SP (reg 31) = #x1244;
  ;; MOVZ XZR, #0x9999 and ORR XZR, X1, X2 must leave SP (reg 31) untouched and known.
  (testa64-fold-begin)
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::movz-64 :rd 8 :imm16 #x1234 :hw 0))
  (assert (and (logbitp 8 *rec-kn*) (= (aref *rec-kv* 8) #x1234)))
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::add-addsub-imm-64 :rd 31 :rn 8 :imm12 #x10 :sh 0))
  (assert (and (logbitp 31 *rec-kn*) (= (aref *rec-kv* 31) #x1244)))
  ;; MOVZ XZR, #0x9999 (rd=31, wz=31): must NOT overwrite SP (#x1244)
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::movz-64 :rd 31 :imm16 #x9999 :hw 0))
  (assert (and (logbitp 31 *rec-kn*) (= (aref *rec-kv* 31) #x1244)))
  ;; ORR XZR, X1, X2 (unknown inputs, rd=31, wz=31): must NOT clear SP bit in *rec-kn*
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::orr-log-shift-64 :rd 31 :rn 1 :rm 2 :shift 0 :imm6 0))
  (assert (and (logbitp 31 *rec-kn*) (= (aref *rec-kv* 31) #x1244)))
  (format t "a64-pass1-xzr: OK~%"))

(test-ppc-known)
(test-a64-known)
(test-a64-pass1-xzr)
(test-mips-pass1)
