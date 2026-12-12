;;;; ops.lisp - the CDC 1604's instruction codes and times, and DEFC48, an instruction instantiated per model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [C1604RM] 2-7 to 2-10 ("Order of instructions"): the 62 codes 01-76,
;;;; f (6 bits), b (3: an index register, indirect addressing at 7, or a
;;;; jump or stop condition j), m (15: an address m, an operand y or a
;;;; shift count k). 00 and 77 are a fault stop. TIME is the manual's
;;;; average in tenths of a microsecond (for a shift, a search, a multiply,
;;;; its base; the rest per step is not priced).
;;;;
;;;;   (c48op NAME CODE MODELS TIME)

(in-package :isa.cdc48)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cdc48-ops* nil "((name encoding models time) ...)")
  (defparameter *cdc48-all* '(:cdc1604 :cdc3600))
  (defun cdc48-encodings (&optional m)
    (remove-if-not (lambda (e) (or (null m) (member m (third e)))) (reverse *cdc48-ops*)))
  (defun cdc48-entry (name m)
    (find-if (lambda (e) (and (eq (first e) name) (member m (third e)))) *cdc48-ops*))
  (defun cdc48-encoding (name m) (second (cdc48-entry name m)))
  (defun cdc48-cycles (name m) (fourth (cdc48-entry name m))))

(defmacro c48op (name code models time)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (push (list ',name ,(format nil "~6,'0B b:3 m:15" code) ',(if (eq models :all) *cdc48-all* models) ,time)
           *cdc48-ops*)
     ',name))

(defmacro c48ops (models &rest rows)
  `(progn ,@(mapcar (lambda (r) `(c48op ,(first r) ,(second r) ,models ,(third r))) rows)))

(c48ops :all
  ;; shifting
  (ars #o01 28) (qrs #o02 28) (lrs #o03 28) (als #o05 28) (qls #o06 28) (lls #o07 28)
  ;; no address
  (enq #o04 30) (ena #o10 30) (ina #o11 30) (eni #o50 30) (ini #o51 30)
  ;; data transmission
  (lda #o12 72) (lac #o13 72) (ldq #o16 72) (lqc #o17 72) (sta #o20 72) (stq #o21 72)
  (liu #o52 72) (lil #o53 72) (siu #o56 72) (sil #o57 72)
  ;; fixed arithmetic
  (add #o14 72) (sub #o15 72) (mui #o24 252) (dvi #o25 652) (muf #o26 252) (dvf #o27 652)
  ;; floating arithmetic, scaling
  (fad #o30 188) (fsb #o31 188) (fmu #o32 360) (fdv #o33 560) (sca #o34 28) (scq #o35 28)
  ;; jumps and stops
  (ajp #o22 72) (qjp #o23 72) (slj #o75 72) (sls #o76 72)
  ;; address modification
  (sau #o60 72) (sal #o61 72) (isk #o54 56) (ijp #o55 44)
  ;; storage test
  (ssk #o36 88) (ssh #o37 128)
  ;; logical
  (sst #o40 72) (scl #o41 72) (scm #o42 72) (ssu #o43 74) (ldl #o44 74) (adl #o45 74) (sbl #o46 74)
  (stl #o47 72)
  ;; storage search
  (eqs #o64 40) (ths #o65 40) (meq #o66 40) (mth #o67 40)
  ;; replace
  (rad #o70 132) (rsb #o71 132) (rao #o72 132) (rso #o73 132)
  ;; transfer, external function
  (int #o62 40) (out #o63 40) (exf #o74 40)
  ;; the fault codes
  (fault0 #o00 0) (fault77 #o77 0))

;;; CDC 3300 (3000 lower series, 24-bit words, one 24-bit instruction per word):
;;; distinct lower-3000 opcode table (not a 1604 cut-down; [C3200RM]/[C3300RM],
;;; exact sub-codes not transcribed from the scan are marked unverified in docs/refs.md).
(c48ops (:cdc3300)
  ;; control, jumps and stops
  (hlt   #o00 0)  (ujp #o01 18) (rtj #o02 25) (azj #o03 18) (qzj #o04 18)
  (ise   #o05 22) (ijp #o06 20) (slj #o07 18)
  ;; shifting (24-bit A/Q, 48-bit AQ)
  (ars   #o10 15) (qrs #o11 15) (lrs #o12 18) (als #o13 15)
  ;; immediate / enter / increase
  (ena   #o14 14) (enq #o15 14) (qls #o16 15) (lls #o17 18)
  ;; data transmission (24-bit)
  (lda   #o20 25) (ldq #o21 25) (lac #o22 25) (lqc #o23 25)
  (ina   #o24 14) (inq #o25 14) (ldi #o26 25) (sti #o27 25)
  ;; fixed-point 24-bit one's-complement arithmetic & replace
  (add   #o30 25) (sub #o31 25) (adm #o32 40) (sbm #o33 40)
  (ao    #o34 38) (so  #o35 38) (mui #o36 90) (dvi #o37 180)
  ;; store, scale and logical (24-bit)
  (sta   #o40 25) (stq #o41 25) (sa  #o42 35) (sca #o43 20)
  (ldl   #o44 26) (stl #o45 26) (sst #o46 25) (scl #o47 25)
  (scm   #o50 25) (ssu #o51 28) (adl #o52 26)
  ;; index immediate, storage test, search & 6-bit character
  (eni   #o53 14) (ini #o54 14) (ssk #o55 30) (ssh #o56 38) (eqs #o57 30)
  (lch   #o60 28) (sch #o61 36)
  ;; I/O transfers, external/executive functions & stops
  (inp   #o62 30) (out #o63 30) (exf #o74 25) (sls #o76 18) (hlt77 #o77 0))

;; (defc48 NAME options... body): NAME's semantics for every 48-bit model whose table has it
(defmacro defc48 (name &rest options-and-body)
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    (unless (find name *cdc48-ops* :key #'first)
      (error "DEFC48 ~S: no such code in ops.lisp" name))
    `(progn
       ,@(loop for m in (cdc48-models)
               for e = (and (not (member :word24 (cdc48-model-prop m :features nil)))
                            (cdc48-entry name m))
               when e
                 collect `(definsn ,(cdc48-model-isa m) ,name ,(second e) ,@opts
                            (block c48-sem ,@body 0)))
       ',name)))

;; (defc48-24 NAME options... body): NAME's semantics for every 24-bit (:word24) model whose table has it
(defmacro defc48-24 (name &rest options-and-body)
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    (unless (find name *cdc48-ops* :key #'first)
      (error "DEFC48-24 ~S: no such code in ops.lisp" name))
    `(progn
       ,@(loop for m in (cdc48-models)
               for e = (and (member :word24 (cdc48-model-prop m :features nil))
                            (cdc48-entry name m))
               when e
                 collect `(definsn ,(cdc48-model-isa m) ,name ,(second e) ,@opts
                            (block c48-sem ,@body 0)))
       ',name)))
