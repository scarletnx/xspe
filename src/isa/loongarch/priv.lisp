;;;; priv.lisp - the privileged instructions: CSR and IOCSR access, the TLB, the page walk, ERTN, IDLE, CACOP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 ch. 4. DEFLA puts the level's check before each body (IPE), and
;;;; in a user-level build that check is the whole instruction (defla.lisp,
;;;; *LA-PRIVILEGED*): the functions that the bodies call are csr.lisp's and
;;;; mmu.lisp's, which only a system build has.

(in-package :isa.loongarch)

;;; ---- CSR instructions ([LAREF] 4.2.1) -------------------------------------

(defla csrrd (:doc "CSR Read")
  (set-reg gpr rd (la-wrap (la-csr-read cpu csr))))

;; a write of a read-only CSR is INE ([QEMU] insn_trans/trans_privileged.c.inc)
(defla csrwr (:doc "CSR Write (Exchange rd with CSR)")
  (when (= (la-csr-kind csr) 2) (raise :illegal))
  (let ((old (la-csr-read cpu csr))
        (new (la-reg-u rd)))
    (la-csr-write cpu csr new)
    (set-reg gpr rd (la-wrap old))))

(defla csrxchg (:doc "CSR Masked Exchange (mask in rj, new value in rd)")
  (when (= (la-csr-kind csr) 2) (raise :illegal))
  (let* ((old (la-csr-read cpu csr))
         (mask (la-reg-u rj))
         (val (la-reg-u rd)))
    (la-csr-write cpu csr (logior (logand old (wrap 64 (lognot mask))) (logand val mask)))
    (set-reg gpr rd (la-wrap old))))

;;; ---- IOCSR instructions ([LAREF] 4.2.2) -----------------------------------

(defmacro define-la-iocsr (rd-name wr-name bytes signed doc)
  "a read, sign-extended when SIGNED, and a write of BYTES at rj through the machine's hook (bus.lisp)"
  (let ((bits (* 8 bytes)))
    `(progn
       (defla ,rd-name (:doc ,(format nil "IOCSR Read ~A" doc))
         (let ((v (wrap ,bits (la-iocsr-read (wrap 32 (reg gpr rj)) ,bytes))))
           (set-reg gpr rd ,(if signed `(la-wrap (sext ,bits v)) 'v))))
       (defla ,wr-name (:doc ,(format nil "IOCSR Write ~A" doc))
         (la-iocsr-write (wrap 32 (reg gpr rj)) ,bytes (wrap ,bits (reg gpr rd)))))))

(define-la-iocsr iocsrrd.b iocsrwr.b 1 t "Byte")
(define-la-iocsr iocsrrd.h iocsrwr.h 2 t "Halfword")
(define-la-iocsr iocsrrd.w iocsrwr.w 4 t "Word")
(define-la-iocsr iocsrrd.d iocsrwr.d 8 nil "Doubleword")

;;; ---- the TLB ([LAREF] 4.2.4) ----------------------------------------------

(defla tlbsrch (:doc "TLB Search")
  (la-tlbsrch cpu))

(defla tlbrd (:doc "TLB Read")
  (la-tlbrd cpu))

(defla tlbwr (:doc "TLB Write at TLBIDX.Index")
  (la-tlbwr cpu))

(defla tlbfill (:doc "TLB Fill where the hardware chooses")
  (la-tlbfill cpu))

(defla tlbclr (:doc "TLB Clear of this ASID's entries")
  (la-tlbclr cpu 0))

(defla tlbflush (:doc "TLB Flush")
  (la-tlbclr cpu 1))

(defla invtlb (:doc "Invalidate the TLB entries that op names")
  (when (> imm 6) (raise :illegal))
  (la-invtlb cpu imm (wrap 32 (logand (reg gpr rj) 1023)) (la-reg-u rk)))

;;; ---- the software page walk ([LAREF] 4.2.5) -------------------------------

(defla lddir (:doc "Load Page Directory Entry of level imm")
  (let ((v (la-lddir cpu (la-reg-u rj) imm)))
    (la-exc-exit)
    (set-reg gpr rd v)))

(defla ldpte (:doc "Load Page Table Entry, the even (0) or odd (1) one, for a refill")
  (la-ldpte cpu (la-reg-u rj) (if (= imm 0) 0 1))
  (la-exc-exit))

;;; ---- caches, return and idle ([LAREF] 4.2.3, 4.2.6) -----------------------

;; No cache is modelled: storage is coherent with fetches and devices at every
;; instruction, so nothing is left to write back or invalidate ([QEMU] does the same).
(defla cacop (:doc "Cache Operation")
  nil)

(defla ertn (:doc "Exception Return ([LAREF] 4.2.6.1)")
  (let ((target (la-ertn cpu)))
    (branch-to target)))

(defla idle (:doc "Idle until an interrupt")
  (raise :idle))
