;;;; ctl.lisp - TI TMS320C6000 control registers through MVC: what reads give and writes change.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From the register descriptions of [TIC6X-CPU] chapter 2 and the table of MVC. MVC has
;;;; no delay slot; a write of ISR or ICR reaches IFR one cycle later.

(in-package :isa.c6x)

(defc6xfn cr-exists (idx)
  "1 if the model has control register IDX."
  (if (or (<= idx +cr-nrp+) (= idx +cr-pce1+)
          (feature-case (:c64x (= idx +cr-gfpgfr+)) (t nil))
          (feature-case (:c67x (and (>= idx +cr-fadcr+) (<= idx +cr-fmcr+))) (t nil))
          (feature-case (:c64xp (or (= idx +cr-tscl+) (= idx +cr-tsch+)
                                    (and (>= idx +cr-ilc+) (<= idx +cr-rep+))
                                    (= idx +cr-dnum+)
                                    (and (>= idx +cr-ssr+) (<= idx +cr-gplyb+))
                                    (and (>= idx +cr-dier+) (<= idx +cr-efr+))
                                    (= idx +cr-ierr+)))
            (t nil)))
      1 0))

(defc6xfn user-mode ()
  "1 in the User mode of C64x+."
  (feature-case (:c64xp (if (= (ldb (byte 2 6) (reg cr +cr-tsr+)) 1) 1 0)) (t 0)))

(defun c6x-cr-restricted (idx)
  "1 if User mode may not touch control register IDX [TIC6X-CPU] 8.2.4.1."
  (declare (type (unsigned-byte 32) idx))
  (case idx
    ((2 3 4 5 #x0f #x19 #x1b #x1c #x1d #x1f) 1)
    (t 0)))

(defc6xfn check-cr (idx)
  "0 if the access is allowed; otherwise its exception is raised."
  (cond
    ((= (mcall cr-exists idx) 0) (raise :illegal))
    ((and (= (mcall user-mode) 1) (= (c6x-cr-restricted idx) 1)) (raise :access)))
  0)

(defun c6x-highest (flags)
  "The lowest-numbered, so highest-priority, interrupt of FLAGS; 0 if none."
  (declare (type (unsigned-byte 32) flags))
  (if (= flags 0) 0 (the (unsigned-byte 32) (ctz 32 flags))))

(defc6xfn cr-read (idx)
  (case idx
    (#x05 (logior (logand (reg cr +cr-istp+) #xFFFFFC00)
                  (ash (c6x-highest (logand (reg cr +cr-ifr+) (reg cr +cr-ier+) #xFFFE)) 5)))
    (#x0a (set-reg cr +cr-tsch+ (ldb (byte 32 32) (c6x-tsc cpu))) ; TSCH keeps the matching half
          (ldb (byte 32 0) (c6x-tsc cpu)))
    (#x10 (logand (c6x-pc cpu) #xFFFFFFE0))
    (t (reg cr idx))))

(defc6xfn put-bits (idx val mask)
  "The bits MASK of control register IDX become those of VAL."
  (c6x-set-cr cpu idx (logior (logand (reg cr idx) (logxor mask #xFFFFFFFF)) (logand val mask)) 0))

(defc6xfn cr-write (idx val)
  (let ((user (mcall user-mode)))
    (case idx
      (#x00 (mcall put-bits idx val #x03FFFFFF))
      ;; SAT can only be cleared; the identification and the endianness are fixed.
      (#x01 (mcall put-bits idx (logand val (logior (reg cr +cr-csr+) #xFFFFFDFF))
                   (if (= user 1) #x201 #xFEFF)))
      (#x02 (c6x-or-cr cpu +cr-ifr+ (logand val #xFFF0) 1))
      (#x03 (let ((slot (logand (+ (c6x-cycle cpu) 1) 15)))
              (setf (aref (c6x-if-clr cpu) slot) (logand val #xFFF0)
                    (c6x-left cpu) (max (c6x-left cpu) 2))
              0))
      ;; The reset interrupt is always enabled, and NMIE can only be set.
      (#x04 (mcall put-bits idx (logior val 1 (logand (reg cr +cr-ier+) 2)) #xFFF3))
      (#x05 (mcall put-bits idx val #xFFFFFC00))
      ;; Any write of TSCL starts the counter.
      (#x0a (setf (c6x-tsc-on cpu) 1) 0)
      ((#x0b #x10 #x11) 0) ; TSCH, PCE1 and DNUM are read only
      ((#x12 #x13 #x14) (mcall put-bits idx val #x07FF07FF))
      (#x15 (mcall put-bits idx val #x3F))
      (#x18 (mcall put-bits idx val #x070000FF))
      ;; GEE stays set until reset; the CPU alone writes CXM, INT, EXC, SPLX and IB.
      (#x1a (mcall put-bits idx (logior val (logand (reg cr +cr-tsr+) 4)) (if (= user 1) #x03 #x1F)))
      (#x1b (mcall put-bits idx val #x0000C6DF))
      (#x1c (mcall put-bits idx val #x0001C6DF))
      (#x1d (c6x-set-cr cpu +cr-efr+ (logand (reg cr +cr-efr+) (logxor val #xFFFFFFFF)) 0))
      (#x1f (mcall put-bits idx val #x1FF))
      (t
       ;; The loop buffer sees ILC and RILC four cycles after the write.
       (when (= idx +cr-ilc+) (setf (c6x-lp-ilc-at cpu) (c6x-cycle cpu)))
       (when (= idx +cr-rilc+) (setf (c6x-lp-rilc-at cpu) (c6x-cycle cpu)))
       (c6x-set-cr cpu idx val 0)))))

(defc6x mvc.from_cr (:doc "mvc.S2 cr, dst")
  (mcall check-cr src2)
  (when (= (c6x-exc cpu) 0) (set-rf! 1 dst (mcall cr-read src2))))
(defc6x mvc.to_cr (:doc "mvc.S2 xsrc2, cr")
  (mcall check-cr dst)
  (when (= (c6x-exc cpu) 0) (mcall cr-write dst (rf (xside 1 x) src2))))
