;;;; sys.lisp - LoongArch traps, assertions, the stable counter and CPUCFG: the unprivileged system instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 section 2.2.10 (Other Misc). The privileged ones are in priv.lisp.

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

;; [LAREF] 2.2.10.4: MISC.DRDTL has a bit for each level below which the counter is privileged
(defmacro define-la-rdtime (name doc part)
  `(defla ,name (:doc ,doc)
     (la-sys-case
      (when (logbitp (+ 4 (logand (la-csr crmd) 3)) (la-csr misc)) (raise :ipe))
      nil)
     (let* ((cnt (loongarch-timer cpu))
            (tid (aref (loongarch-csr cpu) +csr-tid+)))
       (set-reg gpr rd ,part)
       (set-reg gpr rj (la-wrap tid)))))

(define-la-rdtime rdtimel.w "Read Stable Counter Low Word and Counter ID" (la-word-res (wrap 32 cnt)))
(define-la-rdtime rdtimeh.w "Read Stable Counter High Word and Counter ID" (la-word-res (ldb (byte 32 32) cnt)))
(define-la-rdtime rdtime.d "Read Stable Counter Doubleword and Counter ID" cnt)

(defmacro la-feature-bits (base &rest bits)
  "BASE and the bits (feature bit) of the features that the model has"
  `(logior ,base ,@(loop for (f b) in bits collect `(feature-case (,f ,(ash 1 b)) (t 0)))))

(defun la-cpucfg (idx)
  "CPUCFG word IDX ([LAREF] 2.2.10.5). The values are [QEMU] target/loongarch/cpu.c's: the la464's, or the
   la132's for LA32, with words 1 and 2 naming the features of this model"
  (declare (type (unsigned-byte 32) idx))
  (with-isa (loongarch)
    (case idx
      (0 (feature-case (:la64 #x0014C010) (t #x00148042)))                      ; PRID
      ;; ARCH (0-1), PGMMU 2, PALEN - 1 (4-11), VALEN - 1 (12-19), UAL 20, RI 21, EP 22, RPLV 23, HP 24
      (1 (feature-case (:la64 (la-feature-bits #x01F2F2F6 (:iocsr 3) (:crc 25)))
                       (t (la-feature-bits #x0111F1F5 (:iocsr 3) (:crc 25)))))
      ;; FP_VER 1 (3-5); LLFTP 14 and its version 1 (15-17): the constant timer
      (2 (la-feature-bits #xC000 (:fp 0) (:f 1) (:d 2) (:fp 3) (:lsx 6) (:lasx 7) (:lspw 21) (:lam 22)
                          (:frecipe 25) (:lam-bh 27) (:lamcas 28) (:llacq 29)))
      ;; CCDMA 0, UCACC 2, LLEXC 3, SCDLY 4, LLDBAR 5, ITLBHMC 6, ICHMC 7, SPW_LVL 4 (8-10), SPW_HP_HF 11
      (3 (feature-case (:la64 #xCFD) (t 0)))
      (4 (feature-case (:la64 100000000) (t 0)))                                                            ; the timer's clock, Hz
      (5 (feature-case (:la64 #x00010001) (t 0)))                                                           ; its multiplier and divisor
      ;; the caches: L1I, L1D, L2 unified and private, L3 unified, inclusive; each size's ways, sets, line
      (16 (feature-case (:la64 #x2C3D) (t 0)))
      ((17 18) (feature-case (:la64 #x06080003) (t 0)))
      (19 (feature-case (:la64 #x0608000F) (t 0)))
      (20 (feature-case (:la64 #x060E000F) (t 0)))
      (t 0))))

(defun la-cpucfg-at (rj)
  "the word that the register RJ names: a number that is no word reads 0"
  (declare (type (unsigned-byte 64) rj))
  (if (< rj 32) (la-cpucfg (wrap 32 rj)) 0))

(defla cpucfg (:doc "Read CPU Configuration Word ([LAREF] 2.2.10.5)")
  (set-reg gpr rd (la-word-res (la-cpucfg-at (la-reg-u rj)))))
