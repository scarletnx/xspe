;;;; cis_prog.lisp - a PDP-11 CIS program run on pdp1144c (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises CIS character string (MOVC, LOCC, MATC), numeric decimal
;;;; (CVTLN, ADDN, CVTNL) and packed decimal (CVTLP, ADDP, MULP, DIVP,
;;;; ASHP, CVTPL, inline ADDPI) instructions in a single guest binary lowered
;;;; to C via ctil.

(in-package :isa.pdp11)

(defconstant +cis-org+ #o1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cis-prog-forms*
    '(;; 1. MOVC: copy "AB" (len 2) to #o2020 (len 4) padded with '*'
      (mov (imm 2) r0) (mov (imm #o2000) r1)
      (mov (imm 4) r2) (mov (imm #o2020) r3)
      (mov (imm #x2A) r4)
      (movc)
      ;; 2. LOCC: locate '*' in #o2020 (len 4) -> R0=2, R1=#o2022
      (mov (imm 4) r0) (mov (imm #o2020) r1)
      (mov (imm #x2A) r4)
      (locc)
      (mov r0 (abs #o2100))
      ;; 3. CVTLN + ADDN + CVTNL: 1000 + 234 = 1234 -> #o2102/#o2104
      (mov (imm #o50004) r0) (mov (imm #o2040) r1)
      (clr r2) (mov (imm 1000) r3)
      (cvtln)
      (mov (imm #o50004) r0) (mov (imm #o2050) r1)
      (clr r2) (mov (imm 234) r3)
      (cvtln)
      (mov (imm #o50004) r0) (mov (imm #o2050) r1)
      (mov (imm #o50004) r2) (mov (imm #o2040) r3)
      (addn)
      (mov (imm #o50004) r0) (mov (imm #o2040) r1)
      (cvtnl)
      (mov r3 (abs #o2102))
      ;; 4. Packed: CVTLP(120), CVTLP(15), MULP -> 1800, DIVP by 15 -> 120,
      ;;    ASHP >> 1 -> 12, CVTPL -> R3 = 12
      (mov (imm #o60005) r0) (mov (imm #o2060) r1)
      (clr r2) (mov (imm 120) r3)
      (cvtlp)
      (mov (imm #o60005) r0) (mov (imm #o2070) r1)
      (clr r2) (mov (imm 15) r3)
      (cvtlp)
      (mov (imm #o60005) r0) (mov (imm #o2070) r1)
      (mov (imm #o60005) r2) (mov (imm #o2060) r3)
      (mov (imm #o60005) r4) (mov (imm #o2074) r5)
      (mulp)
      (mov (imm #o60005) r0) (mov (imm #o2070) r1)
      (mov (imm #o60005) r2) (mov (imm #o2074) r3)
      (mov (imm #o60005) r4) (mov (imm #o2060) r5)
      (divp)
      (mov (imm #o60005) r0) (mov (imm #o2060) r1)
      (mov (imm #o60005) r2) (mov (imm #o2074) r3)
      (mov (imm #x00FF) r4)
      (ashp)
      (mov (imm #o60005) r0) (mov (imm #o2074) r1)
      (cvtpl)
      (mov r3 (abs #o2104))
      (halt))))

(defvar *cis-cpu* (make-pdp11))
(declaim (type pdp11 *cis-cpu*))

(defmacro store-cis-prog ()
  (let ((ws (pdp11-assemble :pdp1144c *cis-prog-forms* +cis-org+)))
    `(progn ,@(loop for w in ws for a from +cis-org+ by 2
                    collect `(mem-write 16 ,a ,w :le)))))

(define-entry main "main" ()
  (store-cis-prog)
  (mem-write 8 #o2000 #x41 :le) ; 'A'
  (mem-write 8 #o2001 #x42 :le) ; 'B'
  (pdp1144c-start *cis-cpu* +cis-org+ #o3000)
  (let ((n (pdp1144c-run *cis-cpu* 200)))
    (host-write-string "pdp1144c cis ran ")
    (host-write-dec n)
    (host-write-string " stop ")
    (host-write-dec (pdp11-stop *cis-cpu*))
    (host-write-string " locc=")
    (host-write-dec (mem-read 16 #o2100 :le))
    (host-write-string " addn=")
    (host-write-dec (mem-read 16 #o2102 :le))
    (host-write-string " pk=")
    (host-write-dec (mem-read 16 #o2104 :le))
    (host-write-string " dst=")
    (dotimes (i 4)
      (host-write-hex (mem-read 8 (+ #o2020 i) :le) 2))
    (host-newline)))

#-ctil (main)
