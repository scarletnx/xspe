;;;; state.lisp - Altera/Intel Nios II architected state, control registers and CDX helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architected state:
;;;;   r[0..31]    32 x 32-bit general-purpose registers (r0 hardwired to 0; r26=gp, r27=sp, r28=fp,
;;;;               r29=ea, r30=ba/sstatus, r31=ra)
;;;;   ctl[0..31]  32 x 32-bit control registers (0=status, 1=estatus, 2=bstatus, 3=ienable,
;;;;               4=ipending, 5=cpuid, 7=exception, 8=pteaddr, 9=tlbacc, 10=tlbmisc, 12=badaddr,
;;;;               13=config, 14=mpubase, 15=mpuacc)
;;;;   pc, npc     32-bit program counter and next PC
;;;;   ll-valid/ll-addr  R2 LDEX/STEX load-linked reservation

(in-package :isa.nios2)

(defstruct (nios2 (:conc-name nios2-))
  (r (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (ctl (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (ll-valid 0 :type (unsigned-byte 8))
  (ll-addr 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (imm 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8))
  (refused 0 :type (unsigned-byte 8)))

;;; Exception cause codes (Nios II exception.CAUSE conventions)
(defconstant +exc-none+ 0)
(defconstant +exc-trap+ 3)
(defconstant +exc-illegal+ 4)
(defconstant +exc-break+ 5)
(defconstant +exc-divzero+ 8)
(defconstant +exc-unaligned+ 6)
(defconstant +exc-refused+ 16)
(defconstant +refused-undescribed+ 1)

;;; Control register indices
(defconstant +ctl-status+ 0)
(defconstant +ctl-estatus+ 1)
(defconstant +ctl-bstatus+ 2)
(defconstant +ctl-ienable+ 3)
(defconstant +ctl-ipending+ 4)
(defconstant +ctl-cpuid+ 5)
(defconstant +ctl-exception+ 7)

(defregs nios2
  (r :count 32 :width 32 :role :gpr :slot nios2-r :zero 0)
  (ctl :count 32 :width 32 :slot nios2-ctl))

(defcontrol nios2 :pc (nios2-pc cpu) :npc (nios2-npc cpu) :addr-width 32 :insn-bytes :variable :rel-base :npc)
(defmem nios2 :order :le :addr-width 32)

(defexceptions nios2 :place (nios2-exc cpu)
  :exit (return-from n2-sem 0)
  :kinds ((:trap +exc-trap+)
          (:illegal +exc-illegal+)
          (:break +exc-break+)
          (:divzero +exc-divzero+)
          (:unaligned +exc-unaligned+)
          (:not-described +exc-refused+)))

(defmacro refuse (what)
  `(progn (setf (nios2-refused cpu) ,what) (raise :not-described)))

(defmacro n2-load (n a) `(with-isa (nios2) (mem ,n ,a)))
(defmacro n2-store (n a v) `(with-isa (nios2) (set-mem ,n ,a ,v)))

;;; ---- Register helpers (r0 hardwired 0) -------------------------------------

(defmacro gr (idx) `(reg r ,idx))
(defmacro grs (idx) `(sext 32 (reg r ,idx)))
(defmacro set-r (idx v)
  (let ((i (gensym "I")) (val (gensym "V")))
    `(let ((,i ,idx) (,val (wrap 32 ,v)))
       (when (/= ,i 0) (set-reg r ,i ,val)))))

;;; ---- R2 CDX lookup tables (from GNU binutils opcodes/nios2-opc.c) ----------

(defun n2-reg3 (r3)
  "Map 3-bit CDX register index (0..7) -> GPR index {16,17,2,3,4,5,6,7}."
  (declare (type (unsigned-byte 3) r3))
  (case r3
    (0 16) (1 17) (2 2) (3 3) (4 4) (5 5) (6 6) (t 7)))

(defun n2-asi-imm (i3)
  "Map 3-bit addi.n/subi.n enumeration -> {1,2,4,8,16,32,64,128}."
  (declare (type (unsigned-byte 3) i3))
  (ash 1 i3))

(defun n2-shi-imm (s3)
  "Map 3-bit slli.n/srli.n enumeration -> {1,2,3,8,12,16,24,31}."
  (declare (type (unsigned-byte 3) s3))
  (case s3
    (0 1) (1 2) (2 3) (3 8) (4 12) (5 16) (6 24) (t 31)))

(defun n2-andi-imm (i4)
  "Map 4-bit andi.n enumeration -> {1,2,3,4,8,0xf,0x10,0x1f,0x20,0x3f,0x7f,0x80,0xff,0x7ff,0xff00,0xffff}."
  (declare (type (unsigned-byte 4) i4))
  (case i4
    (0 1) (1 2) (2 3) (3 4) (4 8) (5 #xF) (6 #x10) (7 #x1F)
    (8 #x20) (9 #x3F) (10 #x7F) (11 #x80) (12 #xFF) (13 #x7FF) (14 #xFF00) (t #xFFFF)))

(defun n2-movi-imm (i7)
  "Map 7-bit movi.n enumeration: 127->-1, 126->-2, 125->0xFF, 0..124->0..124."
  (declare (type (unsigned-byte 7) i7))
  (case i7
    (127 #xFFFFFFFF)
    (126 #xFFFFFFFE)
    (125 #x000000FF)
    (t i7)))

;;; ---- 32-bit rotate helpers -------------------------------------------------

(defun n2-rol32 (x sh)
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 5) sh))
  (if (= sh 0)
      x
      (logior (wrap 32 (ash x sh)) (ash x (- sh 32)))))

(defun n2-ror32 (x sh)
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 5) sh))
  (if (= sh 0)
      x
      (logior (ash x (- sh)) (wrap 32 (ash x (- 32 sh))))))
