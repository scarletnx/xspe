;;;; sys.lisp - LoongArch system, CSR, IOCSR, timer, CPUCFG, assertion and TLB semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 sections 2.2.10 (Other Misc) and chapter 4 (Privileged).

(in-package :isa.loongarch)

;;; ---- Traps, assertions, timer and CPUCFG ([LAREF] 2.2.10) -----------------

(defla break (:doc "Breakpoint Exception")
  (raise :break))

(defla syscall (:doc "System Call Exception")
  (raise :syscall))

(defla dbcl (:doc "Debug Call Exception")
  (raise :dbcl))

(defla asrtle.d (:doc "Assert Signed Less or Equal")
  (when (> (sext 64 (reg gpr rj)) (sext 64 (reg gpr rk)))
    (raise :bce)))

(defla asrtgt.d (:doc "Assert Signed Greater Than")
  (when (<= (sext 64 (reg gpr rj)) (sext 64 (reg gpr rk)))
    (raise :bce)))

(defla rdtimel.w (:doc "Read Stable Counter Low Word and Counter ID")
  (let ((cnt (loongarch-timer cpu))
        (tid (la-csr-read cpu +csr-tid+)))
    (set-reg gpr rd (la-word-res (wrap 32 cnt)))
    (set-reg gpr rj (la-word-res (wrap 32 tid)))))

(defla rdtimeh.w (:doc "Read Stable Counter High Word and Counter ID")
  (let ((cnt (loongarch-timer cpu))
        (tid (la-csr-read cpu +csr-tid+)))
    (set-reg gpr rd (la-word-res (ldb (byte 32 32) cnt)))
    (set-reg gpr rj (la-word-res (wrap 32 tid)))))

(defla rdtime.d (:doc "Read Stable Counter Doubleword and Counter ID")
  (let ((cnt (loongarch-timer cpu))
        (tid (la-csr-read cpu +csr-tid+)))
    (set-reg gpr rd cnt)
    (set-reg gpr rj tid)))

(defla cpucfg (:doc "Read CPU Configuration Word ([LAREF] 2.2.10.5)")
  (let ((idx (wrap 32 (reg gpr rj))))
    (set-reg gpr rd
             (la-word-res
              (case idx
                ;; Word 0: PRID
                (0 #x0014C010)
                ;; Word 1: ARCH (2=LA64, 0=LA32), PGMMU, IOCSR, PALEN=48, VALEN=48
                (1 (feature-case (:la64 #x2F2F0012) (t #x1F1F0008)))
                ;; Word 2: FP, FP_SP, FP_DP, FP_ver=1, LLFTP, LSPW, LAM
                (2 (feature-case (:la64 #x01004027) (t #x00004027)))
                (t 0))))))

;;; ---- CSR instructions ([LAREF] 4.2.1) -------------------------------------

(defla csrrd (:doc "CSR Read")
  (set-reg gpr rd (la-wrap (la-csr-read cpu csr))))

(defla csrwr (:doc "CSR Write (Exchange rd with CSR)")
  (let ((old (la-csr-read cpu csr))
        (new (la-reg-u rd)))
    (la-csr-write cpu csr new)
    (set-reg gpr rd (la-wrap old))))

(defla csrxchg (:doc "CSR Masked Exchange (mask in rj, new value in rd)")
  (let* ((old (la-csr-read cpu csr))
         (mask (la-reg-u rj))
         (val (la-reg-u rd))
         (updated (logior (logand old (lognot mask)) (logand val mask))))
    (la-csr-write cpu csr updated)
    (set-reg gpr rd (la-wrap old))))

;;; ---- IOCSR instructions ([LAREF] 4.2.2) -----------------------------------

(defla iocsrrd.b (:doc "IOCSR Read Byte")
  (let ((a (logand (reg gpr rj) #xFF)))
    (set-reg gpr rd (aref (loongarch-iocsr cpu) a))))

(defla iocsrrd.h (:doc "IOCSR Read Halfword")
  (let ((a (logand (reg gpr rj) #xFE)))
    (set-reg gpr rd
             (logior (aref (loongarch-iocsr cpu) a)
                     (ash (aref (loongarch-iocsr cpu) (+ a 1)) 8)))))

(defla iocsrrd.w (:doc "IOCSR Read Word")
  (let ((a (logand (reg gpr rj) #xFC)))
    (set-reg gpr rd
             (logior (aref (loongarch-iocsr cpu) a)
                     (ash (aref (loongarch-iocsr cpu) (+ a 1)) 8)
                     (ash (aref (loongarch-iocsr cpu) (+ a 2)) 16)
                     (ash (aref (loongarch-iocsr cpu) (+ a 3)) 24)))))

(defla iocsrrd.d (:doc "IOCSR Read Doubleword")
  (let ((a (logand (reg gpr rj) #xF8)))
    (set-reg gpr rd
             (logior (aref (loongarch-iocsr cpu) a)
                     (ash (aref (loongarch-iocsr cpu) (+ a 1)) 8)
                     (ash (aref (loongarch-iocsr cpu) (+ a 2)) 16)
                     (ash (aref (loongarch-iocsr cpu) (+ a 3)) 24)
                     (ash (aref (loongarch-iocsr cpu) (+ a 4)) 32)
                     (ash (aref (loongarch-iocsr cpu) (+ a 5)) 40)
                     (ash (aref (loongarch-iocsr cpu) (+ a 6)) 48)
                     (ash (aref (loongarch-iocsr cpu) (+ a 7)) 56)))))

(defla iocsrwr.b (:doc "IOCSR Write Byte")
  (let ((a (logand (reg gpr rj) #xFF)))
    (setf (aref (loongarch-iocsr cpu) a) (wrap 8 (reg gpr rd)))))

(defla iocsrwr.h (:doc "IOCSR Write Halfword")
  (let ((a (logand (reg gpr rj) #xFE))
        (v (wrap 16 (reg gpr rd))))
    (setf (aref (loongarch-iocsr cpu) a) (ldb (byte 8 0) v)
          (aref (loongarch-iocsr cpu) (+ a 1)) (ldb (byte 8 8) v))))

(defla iocsrwr.w (:doc "IOCSR Write Word")
  (let ((a (logand (reg gpr rj) #xFC))
        (v (wrap 32 (reg gpr rd))))
    (setf (aref (loongarch-iocsr cpu) a) (ldb (byte 8 0) v)
          (aref (loongarch-iocsr cpu) (+ a 1)) (ldb (byte 8 8) v)
          (aref (loongarch-iocsr cpu) (+ a 2)) (ldb (byte 8 16) v)
          (aref (loongarch-iocsr cpu) (+ a 3)) (ldb (byte 8 24) v))))

(defla iocsrwr.d (:doc "IOCSR Write Doubleword")
  (let ((a (logand (reg gpr rj) #xF8))
        (v (reg gpr rd)))
    (setf (aref (loongarch-iocsr cpu) a) (ldb (byte 8 0) v)
          (aref (loongarch-iocsr cpu) (+ a 1)) (ldb (byte 8 8) v)
          (aref (loongarch-iocsr cpu) (+ a 2)) (ldb (byte 8 16) v)
          (aref (loongarch-iocsr cpu) (+ a 3)) (ldb (byte 8 24) v)
          (aref (loongarch-iocsr cpu) (+ a 4)) (ldb (byte 8 32) v)
          (aref (loongarch-iocsr cpu) (+ a 5)) (ldb (byte 8 40) v)
          (aref (loongarch-iocsr cpu) (+ a 6)) (ldb (byte 8 48) v)
          (aref (loongarch-iocsr cpu) (+ a 7)) (ldb (byte 8 56) v))))

;;; ---- TLB, cache, page-walk, ERTN and IDLE ([LAREF] 4.2.3-6) ---------------

(defla tlbsrch (:doc "TLB Search")
  nil)

(defla tlbrd (:doc "TLB Read")
  nil)

(defla tlbwr (:doc "TLB Write")
  nil)

(defla tlbfill (:doc "TLB Fill")
  nil)

(defla tlbclr (:doc "TLB Clear")
  nil)

(defla tlbflush (:doc "TLB Flush")
  nil)

(defla invtlb (:doc "Invalidate TLB")
  nil)

(defla cacop (:doc "Cache Operation")
  nil)

(defla lddir (:doc "Load Page Directory Entry")
  (set-reg gpr rd (mem 64 (la-addr (la-reg-u rj)))))

(defla ldpte (:doc "Load Page Table Entry")
  nil)

(defla ertn (:doc "Exception Return ([LAREF] 4.2.5)")
  (let ((llb (la-csr-read cpu +csr-llbctl+)))
    (if (= (logand llb 4) 0)
        (setf (loongarch-ll-valid cpu) 0)
        (la-csr-write cpu +csr-llbctl+ (logand llb (lognot 4)))))
  (branch-to (la-addr (la-csr-read cpu +csr-era+))))

(defla idle (:doc "Idle / Wait for Interrupt")
  (raise :idle))
