;;;; ops.lisp - the CDC 12-bit line's function codes per model, from the manuals' tables, and DEFC12, an instruction instantiated per model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No machine-readable source of these codes exists: the tables below are
;;;; typed from the manuals' own tables, each row with its source:
;;;;
;;;;   the 160     [CDC160PM] table 1 and "Instruction repertoire" (codes,
;;;;               modes, storage cycles)
;;;;   the 160-A   [CDC160ARM] Appendix I "Table of Instructions" (A-1, A-2)
;;;;               and chapter III (the forms with E = 00, the storage cycles)
;;;;   the PPs     [C170HR] table 4-9 (the codes by mode), the PP instruction
;;;;               descriptions 4-65 to 4-74 and table 4-11 (minor cycles of
;;;;               100 ns), checked against [DTCYBER] pp.c's ppOp170 table
;;;;
;;;; The instruction word is 24 bits, the word at P in bits 23-12 (F, then E
;;;; or d) and the word at P + 1 in bits 11-0 (the 160-A's G, the PP's m),
;;;; MSB first in DEFINSN's notation. A one-word instruction leaves bits
;;;; 11-0 undecoded. Fields have the same names on every model: d the 6-bit
;;;; E or d, m the 12-bit G or m, x a 3-bit part of E (a bank, a switch
;;;; mask, a location's last digit), y the other part.
;;;;
;;;;   (c12op NAME F E W2 MODELS CYCLES)
;;;;
;;;; F the octal function, E a fixed 6-bit value (an integer), D (the field
;;;; d), (hi x) for a fixed high octal digit and the field x, or (x lo) for
;;;; the field x and a fixed low digit; W2 nil (one word) or M (the field
;;;; m); CYCLES the time in the model's unit (the 160s: storage cycles of
;;;; 6.4 us; the PPs: minor cycles of 100 ns). The same name may have other
;;;; codes on other models (the 160's LDN is 04, the PP's 14).
;;;;
;;;; (defc12 NAME (:line L) (:doc S) body) defines the semantics of NAME for
;;;; every model of line L (:c160 or :pp) whose table has it, as a DEFINSN
;;;; of the model's ISA, BODY in a block C12-SEM that a raise leaves.
;;;; (defc12-group ((NAME MODE CYCLES-unused) ...) options body) is one DEFC12
;;;; per name, the symbol $MODE in BODY replaced by the name's mode, which
;;;; OPERAND and PLACE read (below).

(in-package :isa.cdc12)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cdc12-ops* nil "((name encoding models cycles) ...), the last defined first")

  (defun c12-octal-bits (v n)
    "V as N binary digits"
    (format nil "~v,'0B" n v))

  (defun c12-encoding (f e w2)
    "the 24-bit encoding string of function F, E spec and second word spec"
    (concatenate 'string
                 (c12-octal-bits f 6) " "
                 (cond ((integerp e) (c12-octal-bits e 6))
                       ((symbolp e) (format nil "~(~A~):6" e))
                       ((integerp (first e)) (format nil "~A ~(~A~):3" (c12-octal-bits (first e) 3) (second e)))
                       ((integerp (second e)) (format nil "~(~A~):3 ~A" (first e) (c12-octal-bits (second e) 3)))
                       (t (format nil "~(~A~):3 ~(~A~):3" (first e) (second e))))
                 " "
                 (if w2 (format nil "~(~A~):12" w2) "------------")))

  (defun cdc12-encodings (&optional m)
    "every entry ((name encoding models cycles) ...) in order, of model M (a keyword) when given"
    (remove-if-not (lambda (e) (or (null m) (member m (third e)))) (reverse *cdc12-ops*)))

  (defun cdc12-entry (name m)
    (find-if (lambda (e) (and (eq (first e) name) (member m (third e)))) *cdc12-ops*))

  (defun cdc12-encoding (name m)
    "the encoding string of NAME on model M, or nil"
    (second (cdc12-entry name m)))

  (defun cdc12-words (name m)
    "1 or 2: the words of NAME's instruction on model M"
    (let ((s (remove #\Space (second (cdc12-entry name m)))))
      ;; the last 12 bits decoded (a field m:12) or not (dashes)
      (if (find #\- s) 1 2)))

  (defun cdc12-cycles (name m)
    "the time of NAME on model M in its unit, or nil"
    (fourth (cdc12-entry name m))))

(defmacro c12op (name f e w2 models cycles)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (push (list ',name ,(c12-encoding f e w2) ',models ,cycles) *cdc12-ops*)
     ',name))

;; one row per mode of a group: (c12ops ((name f e w2 cycles) ...) models)
(defmacro c12ops (rows models)
  `(progn ,@(mapcar (lambda (r) `(c12op ,(first r) ,(second r) ,(third r) ,(fourth r) ,models ,(fifth r))) rows)))

;;; ---- the 160 and the 160-A ---------------------------------------------------------

;; the groups of four modes D I F B (F the group's base) and, on the 160-A,
;; the three of two words or E = 00: M (base + 1), C (base + 2), S (base + 3)
(defmacro c160-group (stem base n-cycles d-cycles i-cycles &key (both t) only-160 only-160a no-n n-code)
  (let* ((s (symbol-name stem))
         (nm (lambda (l) (intern (concatenate 'string s l) :isa.cdc12)))
         (models (cond (only-160 '(:cdc160)) (only-160a '(:cdc160a)) (both '(:cdc160 :cdc160a)))))
    `(progn
       ,@(unless no-n `((c12op ,(funcall nm "N") ,n-code d nil ,models ,n-cycles)))
       (c12op ,(funcall nm "D") ,base d nil ,models ,d-cycles)
       (c12op ,(funcall nm "I") ,(1+ base) d nil ,models ,i-cycles)
       (c12op ,(funcall nm "F") ,(+ base 2) d nil ,models ,d-cycles)
       (c12op ,(funcall nm "B") ,(+ base 3) d nil ,models ,d-cycles)
       ,@(unless only-160
           `((c12op ,(funcall nm "M") ,(1+ base) 0 m (:cdc160a) ,i-cycles)
             (c12op ,(funcall nm "C") ,(+ base 2) 0 m (:cdc160a) ,d-cycles)
             (c12op ,(funcall nm "S") ,(+ base 3) 0 nil (:cdc160a) ,d-cycles))))))

;; [CDC160PM] table 1, [CDC160ARM] A-1: operand groups (cycles: N D I)
(c160-group lp #o10 1 2 3 :n-code #o02)
(c160-group ls #o14 1 2 3 :n-code #o03 :only-160 t)
(c160-group sc #o14 1 2 3 :n-code #o03 :only-160a t)
(c160-group ld #o20 1 2 3 :n-code #o04)
(c160-group lc #o24 1 2 3 :n-code #o05)
(c160-group ad #o30 1 2 3 :n-code #o06)
(c160-group sb #o34 1 2 3 :n-code #o07)
;; the groups that write the operand: no N mode, one more cycle
(c160-group st #o40 nil 3 4 :no-n t)
(c160-group sr #o44 nil 3 4 :no-n t)
(c160-group ra #o50 nil 3 4 :no-n t)
(c160-group ao #o54 nil 3 4 :no-n t)

;; stops: the 160's 00 and 77 with any E [CDC160PM] table 1; the 160-A's 0000,
;; 7700 and 7777 [CDC160ARM] 3-11
(c12op err #o00 d nil (:cdc160) 1)
(c12op hlt #o77 d nil (:cdc160) 1)
(c12op err #o00 0 nil (:cdc160a) 1)
(c12op hlt #o77 0 nil (:cdc160a) 1)
(c12op hlt2 #o77 #o77 nil (:cdc160a) 1)

;; the 160's shifts (SHA, 01 with E = 02, 10, 12) and the 160-A's 01 XX
(c12ops ((ls1 #o01 #o02 nil 1) (ls3 #o01 #o10 nil 1) (mut #o01 #o12 nil 1)) (:cdc160 :cdc160a))
(c12ops ((pta #o01 #o01 nil 1) (ls2 #o01 #o03 nil 1) (ls6 #o01 #o11 nil 1) (muh #o01 #o13 nil 1)
         (rs1 #o01 #o14 nil 1) (rs2 #o01 #o15 nil 1)
         (bls #o01 #o00 m 1) (cbc #o01 #o04 nil 1) (ate #o01 #o05 m 1) (atx #o01 #o06 m 1)
         (eta #o01 #o07 nil 1) (cil #o01 #o20 nil 1) (cta #o01 #o30 nil 1)
         (sbu #o01 (4 x) nil 1) (stp #o01 (5 x) nil 3) (ste #o01 (6 x) nil 3))
        (:cdc160a))

;; the 160-A's storage bank controls, 00 1X to 00 7X [CDC160ARM] 3-21
(c12ops ((nop #o00 (0 x) nil 1) (srj #o00 (1 x) nil 1) (sic #o00 (2 x) nil 1) (irj #o00 (3 x) nil 1)
         (sdc #o00 (4 x) nil 1) (drj #o00 (5 x) nil 1) (sid #o00 (6 x) nil 1) (acj #o00 (7 x) nil 1))
        (:cdc160a))

;; jumps [CDC160PM] table 1, [CDC160ARM] 3-23
(c12ops ((zjf #o60 d nil 1) (nzf #o61 d nil 1) (pjf #o62 d nil 1) (njf #o63 d nil 1)
         (zjb #o64 d nil 1) (nzb #o65 d nil 1) (pjb #o66 d nil 1) (njb #o67 d nil 1)
         (jpi #o70 d nil 2) (jfi #o71 d nil 2))
        (:cdc160 :cdc160a))
(c12op jpr #o71 0 m (:cdc160a) 3)

;; normal input and output [CDC160PM] 7-9, [CDC160ARM] 3-24; INP and OUT read
;; the terminating address at P + 1 (their second word), the starting address
;; at P + E
(c12ops ((inp #o72 d m 2) (out #o73 d m 2) (otn #o74 d nil 1) (exf #o75 d nil 2)) (:cdc160 :cdc160a))
(c12op ina #o76 d nil (:cdc160) 1)
(c12ops ((ina #o76 0 nil 1) (hwi #o76 d nil 4) (ota #o76 #o77 nil 1) (exc #o75 0 m 2)
         (ibi #o72 0 m 2) (ibo #o73 0 m 2)
         ;; the selective stops and jumps on the console's switches
         (sls #o77 (0 x) nil 1) (slj #o77 (x 0) m 2) (sjs #o77 (x y) m 2))
        (:cdc160a))

;;; ---- the peripheral processors -----------------------------------------------------
;;;
;;; [C170HR] table 4-9 and table 4-11 (minor cycles); the indexed forms' times
;;; (notes 2 and 4) are taken as an indirect form's *(unverified)*.

(c12ops ((psn #o00 d nil 10) (ljm #o01 d m 20) (rjm #o02 d m 30)
         (ujn #o03 d nil 10) (zjn #o04 d nil 10) (njn #o05 d nil 10) (pjn #o06 d nil 10) (mjn #o07 d nil 10)
         (shn #o10 d nil 10) (lmn #o11 d nil 10) (lpn #o12 d nil 10) (scn #o13 d nil 10)
         (ldn #o14 d nil 10) (lcn #o15 d nil 10) (adn #o16 d nil 10) (sbn #o17 d nil 10)
         (ldc #o20 d m 20) (adc #o21 d m 20) (lpc #o22 d m 20) (lmc #o23 d m 20)
         (psn24 #o24 d nil 10) (psn25 #o25 d nil 10) (rpn #o27 d nil 10)
         (ldd #o30 d nil 20) (add #o31 d nil 20) (sbd #o32 d nil 20) (lmd #o33 d nil 20)
         (std #o34 d nil 20) (rad #o35 d nil 30) (aod #o36 d nil 30) (sod #o37 d nil 30)
         (ldi #o40 d nil 30) (adi #o41 d nil 30) (sbi #o42 d nil 30) (lmi #o43 d nil 30)
         (sti #o44 d nil 30) (rai #o45 d nil 40) (aoi #o46 d nil 40) (soi #o47 d nil 40)
         (ldm #o50 d m 30) (adm #o51 d m 30) (sbm #o52 d m 30) (lmm #o53 d m 30)
         (stm #o54 d m 30) (ram #o55 d m 40) (aom #o56 d m 40) (som #o57 d m 40)
         (crd #o60 d nil 60) (crm #o61 d m 60) (cwd #o62 d nil 60) (cwm #o63 d m 60)
         (ajm #o64 d m 20) (ijm #o65 d m 20) (fjm #o66 d m 20) (ejm #o67 d m 20)
         (ian #o70 d nil 20) (iam #o71 d m 30) (oan #o72 d nil 20) (oam #o73 d m 30)
         (acn #o74 d nil 20) (dcn #o75 d nil 20) (fan #o76 d nil 20) (fnc #o77 d m 20))
        (:pp6000 :pp170))
;; the exchange jump: 260x, 261x, 262x (EXN, MXN, MAN). The 6000's PP has MXN and MAN with
;; the CEJ/MEJ option, which the 6600 model's CP has (src/isa/cdc60/model/cdc6600.lisp):
;; [DTCYBER] pp.c ppOp26 takes them on every model unless CEJ/MEJ is off, its default on
;; (init.c "CEJ/MEJ") *(unverified against [C6000HR])*
(c12ops ((exn #o26 (0 x) nil 10) (mxn #o26 (1 x) nil 10) (man #o26 (2 x) nil 10)) (:pp6000 :pp170))

;;; ---- DEFC12 ------------------------------------------------------------------------

(defmacro defc12 (name &rest options-and-body)
  (let ((opts nil) (line nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((o (pop body)))
               (if (eq (car o) :line) (setq line (cadr o)) (push o opts))))
    (setq opts (nreverse opts))
    (unless (find name *cdc12-ops* :key #'first)
      (error "DEFC12 ~S: no such code in ops.lisp" name))
    `(progn
       ,@(loop for m in (cdc12-models)
               for e = (cdc12-entry name m)
               when (and e (or (null line) (eq (cdc12-model-prop m :line) line)))
                 collect `(definsn ,(cdc12-model-isa m) ,name ,(second e) ,@opts
                            (block c12-sem ,@body 0)))
       ',name)))

(defmacro defc12-group (rows &rest options-and-body)
  "one DEFC12 per row (NAME MODE), $MODE in the body the row's mode"
  `(progn ,@(mapcar (lambda (r) `(defc12 ,(first r) ,@(subst (second r) '$mode options-and-body))) rows)))

;;; ---- operands by mode ----------------------------------------------------------------
;;;
;;;   :n  E (d) itself, 6 bits, the upper bits zero
;;;   :k  the PP's constant dm: d the upper 6 bits, m the lower 12
;;;   :d  the word at d of the direct bank
;;;   :i  the word at the address the word at d (direct bank) holds, in the
;;;       indirect bank
;;;   :f  the word at P + d, :b at P - d (the relative bank)
;;;   :m  the 160-A's memory mode: the word at G (m), indirect bank
;;;   :c  the 160-A's constant mode: G, the instruction's second word
;;;       (its place: P + 1 in the relative bank)
;;;   :s  the 160-A's specific mode: bank 0, location 7777
;;;   :x  the PP's indexed mode: the word at m + (d), or m when d is 0
;;;       ([C170HR] table 4-9, ADR-ADD)

(defmacro place (mode)
  "the word address of MODE's operand"
  (ecase mode
    (:d `(waddr (bank +bank-d+) d))
    (:i `(waddr (bank +bank-i+) (rdw (waddr (bank +bank-d+) d))))
    (:f `(waddr (bank +bank-r+) (adr-add (insn-pc) d)))
    (:b `(waddr (bank +bank-r+) (adr-add (insn-pc) (logxor d #o7777))))
    (:m `(waddr (bank +bank-i+) m))
    (:c `(rel-addr 1))
    (:s `(waddr 0 #o7777))
    (:x `(adr-add m (if (= d 0) 0 (rdw (waddr 0 d)))))))

(defmacro operand (mode)
  "MODE's operand, a positive quantity of the word's bits"
  (case mode
    (:n 'd)
    (:k '(logior (ash d 12) m))
    (:c 'm)
    (t `(rdw (place ,mode)))))
