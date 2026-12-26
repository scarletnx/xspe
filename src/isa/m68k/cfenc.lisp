;;;; cfenc.lisp - ColdFire V2/V3/V4/V4e instruction encodings (ISA_A, ISA_A+, ISA_B, MAC/EMAC, FPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after gen/opcodes.lisp and before the instruction semantic files.
;;;; Inherits the ColdFire-valid subset of 680x0 encodings from *M68K-ENCODINGS*
;;;; into :cfv2, :cfv3, :cfv4 and :cfv4e without modifying generated gen/opcodes.lisp,
;;;; and adds the ColdFire-specific encodings from [CFPRM] (Freescale ColdFire
;;;; Family Programmer's Reference Manual, Rev. 3) and [BINUTILS] m68k-opc.c.

(in-package :isa.m68k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cf-excluded-prefixes*
    '("abcd" "sbcd" "nbcd" "pack" "unpk"
      "chk" "cmp2"
      "bf" "cas" "movep" "moves" "move16"
      "cinv" "cpusha" "cpushp"
      "pflush" "ptest" "plpa" "pmove" "pload" "psave" "prestore" "pvalid"
      "pb" "pdb" "ps" "ptrap"
      "callm" "rtm" "bgnd" "tbl" "lpstop"
      "db" "roxl" "roxr" "rol" "ror" "exg"
      "trapv" "rtd" "rtr" "reset" "bkpt")
    "680x0 mnemonic prefixes absent from ColdFire ISA_A/A+/B [CFPRM]")

  (defun cf-excluded-name-p (name)
    (let* ((s (string-downcase (symbol-name name)))
           (mn (subseq s 0 (or (position #\. s) (length s)))))
      (or (member name '(mulul.ea.d.d mulsl.ea.d.d divul.ea.d.d divsl.ea.d.d
                         movec.creg.r))
          ;; ColdFire has TPF (trapf/trapfw/trapfl), not general TRAPcc
          (and (>= (length mn) 5) (string= mn "trap" :end1 4)
               (not (member mn '("trap" "trapf" "trapfw" "trapfl") :test #'string=)))
          (some (lambda (p)
                  (and (>= (length mn) (length p))
                       (string= mn p :end1 (length p))))
                *cf-excluded-prefixes*))))

  (defun cf-branch-long-p (name)
    "True for 32-bit displacement Bcc.L / BRA.L / BSR.L (ISA_B only [CFPRM])."
    (let* ((s (string-downcase (symbol-name name)))
           (dot (position #\. s))
           (mn (if dot (subseq s 0 dot) s)))
      (and dot (string= (subseq s dot) ".rel")
           (>= (length mn) 3)
           (char= (char mn 0) #\b)
           (char= (char mn (1- (length mn))) #\l))))

  (defun cf-fpu-name-p (name)
    (let ((s (string-downcase (symbol-name name))))
      (and (> (length s) 1) (char= (char s 0) #\f))))

  (defun cf-register-base-encodings ()
    "Add :cfv2/:cfv3/:cfv4/:cfv4e to the applicable base entries of *M68K-ENCODINGS*."
    (setq *m68k-encodings*
          (mapcar
           (lambda (e)
             (destructuring-bind (name enc models args words) e
               (let ((extra nil))
                 (cond
                   ((member name '(halt pulse))
                    (setq extra '(:cfv2 :cfv3 :cfv4 :cfv4e)))
                   ((and (member :m68040 models) (not (cf-excluded-name-p name)))
                    (cond
                      ((cf-fpu-name-p name)
                       (setq extra '(:cfv4e)))
                      ((cf-branch-long-p name)
                       (setq extra '(:cfv4 :cfv4e)))
                      (t
                       (setq extra '(:cfv2 :cfv3 :cfv4 :cfv4e))))))
                 (if extra
                     (list name enc (append models extra) args words)
                     e))))
           *m68k-encodings*)))

  (cf-register-base-encodings))

;;; ---- ColdFire-specific instruction encodings ([CFPRM] Ch. 4 & Ch. 7) --------------

;; ISA_A+: BITREV, BYTEREV, FF1, STRLDSR
(defm68kenc bitrev.d "0000000011000 dy:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "Ds" :words 1)
(defm68kenc byterev.d "0000001011000 dy:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "Ds" :words 1)
(defm68kenc ff1.d "0000010011000 dy:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "Ds" :words 1)
(defm68kenc strldsr.i "0100000011100111 | 0100011011111100"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "#w" :words 2)

;; ISA_B: MVS, MVZ, MOV3Q, SATS, INTTOUCH
(defm68kenc mvsb.ea.d "0111 dx:3 100 em:3 er:3 | ................"
  :in (:cfv4 :cfv4e) :args "*bDd" :words 1)
(defm68kenc mvsw.ea.d "0111 dx:3 101 em:3 er:3 | ................"
  :in (:cfv4 :cfv4e) :args "*wDd" :words 1)
(defm68kenc mvzb.ea.d "0111 dx:3 110 em:3 er:3 | ................"
  :in (:cfv4 :cfv4e) :args "*bDd" :words 1)
(defm68kenc mvzw.ea.d "0111 dx:3 111 em:3 er:3 | ................"
  :in (:cfv4 :cfv4e) :args "*wDd" :words 1)
(defm68kenc mov3q.i.ea "1010 q:3 101 em:3 er:3 | ................"
  :in (:cfv4 :cfv4e) :args "Qd%l" :words 1)
(defm68kenc sats.d "0100110010000 dy:3 | ................"
  :in (:cfv4 :cfv4e) :args "Ds" :words 1)
(defm68kenc inttouch.ai "1111010000101 ay:3 | ................"
  :in (:cfv4 :cfv4e) :args "as" :words 1)

;; Debug instructions: WDDATA.B/.W/.L, WDEBUG.L (all ColdFire cores)
(defm68kenc wddata.b.ea "1111101100 em:3 er:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "|b" :words 1)
(defm68kenc wddata.w.ea "1111101101 em:3 er:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "|w" :words 1)
(defm68kenc wddata.l.ea "1111101110 em:3 er:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "|l" :words 1)
(defm68kenc wdebug.ea "1111101111 em:3 er:3 | 0000000000000011"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "!l" :words 2)

;; MAC / EMAC register moves and MOVCLR ([CFPRM] Ch. 4)
(defm68kenc movel.r.acc "1010 0 acc:2 1 0000 r:4 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.acc.r "1010 0 acc:2 1 1000 r:4 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movclr.acc.r "1010 0 acc:2 1 1100 r:4 | ................"
  :in (:cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.r.accext01 "101010110000 r:4 | ................"
  :in (:cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.accext01.r "101010111000 r:4 | ................"
  :in (:cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.r.accext23 "101011110000 r:4 | ................"
  :in (:cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.accext23.r "101011111000 r:4 | ................"
  :in (:cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.ea.macsr "1010100100 em:3 er:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args ";l" :words 1)
(defm68kenc movel.macsr.r "101010011000 r:4 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.macsr.ccr "1010100111000000 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 1)
(defm68kenc movel.ea.mask "1010110100 em:3 er:3 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args ";l" :words 1)
(defm68kenc movel.mask.r "101011011000 r:4 | ................"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 1)

;; MAC / MSAC register-only and parallel-load forms ([CFPRM] Ch. 4)
(defm68kenc mac.r.r "1010 ry:3 0 acc1:1 rya:1 00 rxa:1 rx:3 | 0000 msz:1 sf:2 0 uy:1 ux:1 0 acc0:1 0000"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 2)
(defm68kenc msac.r.r "1010 ry:3 0 acc1:1 rya:1 00 rxa:1 rx:3 | 0000 msz:1 sf:2 1 uy:1 ux:1 0 acc0:1 0000"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 2)
(defm68kenc mac.ea "1010 rw:3 0 acc1:1 rwa:1 em:3 er:3 | rya:1 ry:3 msz:1 sf:2 0 uy:1 ux:1 msk:1 acc0:1 rxa:1 rx:3"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 2)
(defm68kenc msac.ea "1010 rw:3 0 acc1:1 rwa:1 em:3 er:3 | rya:1 ry:3 msz:1 sf:2 1 uy:1 ux:1 msk:1 acc0:1 rxa:1 rx:3"
  :in (:cfv2 :cfv3 :cfv4 :cfv4e) :args "" :words 2)
