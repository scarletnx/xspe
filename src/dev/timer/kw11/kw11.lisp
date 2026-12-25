;;;; kw11.lisp - DEC KW11-L line clock, KW11-P programmable clock, and VAX ICCS/NICR/ICR + TODR timer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_clk.c, PDP11/pdp11_pclk.c, VAX/vax_cpu1.c), [PDP11PER] *(unverified)*,
;;;; and [VAXARM] Chapter 8 (Interval Clock & Time-of-Year Clock):
;;;;   * PDP-11 16-bit register window (16 bytes, KW11-READ / KW11-WRITE):
;;;;       00h  LKS    KW11-L Line Clock Status (IE bit 6, MON bit 7 W0C, reset 0080h)
;;;;       04h  PCSR   KW11-P Control/Status (RUN 0, RATE 2:1 [0=100kHz,1=10kHz,2=line,3=ext],
;;;;                   FIX 3, MODE 4 [0=single,1=repeat], UPDN 5 [0=down,1=up], IE 6, DONE 7 W0C, ERR 15 W0C)
;;;;       06h  PCSB   KW11-P Count Set Buffer (reload value; write also loads PCTR)
;;;;       08h  PCTR   KW11-P Counter (RO, moves with time)
;;;;   * VAX 32-bit timer register window (16 bytes, KW11-VAX-READ / KW11-VAX-WRITE):
;;;;       00h  ICCS   Interval Clock Control/Status (RUN 0, XFR 4, SGL 5, IE 6, INT 7 W1C, ERR 31 W1C)
;;;;       04h  NICR   Next Interval Count Register (32-bit reload)
;;;;       08h  ICR    Interval Count Register (RO, 1 MHz up-counter wrapping FFFFFFFFh -> NICR)
;;;;       0Ch  TODR   Time-of-Year Register (RW, 100 Hz counter when non-zero; 0 = invalid)
;;;;   * DEV-IRQ bits: 0 = KW11-L IRQ, 1 = KW11-P IRQ, 2 = VAX ICCS IRQ.

(in-package :dev.timer.kw11)

;; KW11-L bits
(defconstant +lks-ie+   #x0040)
(defconstant +lks-mon+  #x0080)

;; KW11-P PCSR bits
(defconstant +pcsr-run+  #x0001)
(defconstant +pcsr-fix+  #x0008)
(defconstant +pcsr-mode+ #x0010)
(defconstant +pcsr-updn+ #x0020)
(defconstant +pcsr-ie+   #x0040)
(defconstant +pcsr-done+ #x0080)
(defconstant +pcsr-err+  #x8000)

;; VAX ICCS bits
(defconstant +iccs-run+ #x00000001)
(defconstant +iccs-xfr+ #x00000010)
(defconstant +iccs-sgl+ #x00000020)
(defconstant +iccs-ie+  #x00000040)
(defconstant +iccs-int+ #x00000080)
(defconstant +iccs-err+ #x80000000)

(defstruct (kw11 (:include dev) (:conc-name kw11-))
  ;; Clock base frequencies (virtual CPU Hz, line frequency 50 or 60 Hz)
  (cpu-hz 1000000 :type u32)
  (line-hz 60 :type u32)
  ;; KW11-L register
  (lks +lks-mon+ :type u16)
  ;; KW11-P registers
  (pcsr 0 :type u16)
  (pcsb 0 :type u16)
  (pctr 0 :type u16)
  ;; VAX ICCS/NICR/ICR/TODR registers
  (iccs 0 :type u32)
  (nicr 0 :type u32)
  (icr 0 :type u32)
  (todr 0 :type u32)
  ;; Fractional cycle accumulators for each clock domain
  (line-acc 0 :type u64)
  (p-acc 0 :type u64)
  (icr-acc 0 :type u64)
  (todr-acc 0 :type u64))

(defun kw11-refresh-irq (k)
  (declare (type kw11 k))
  (let ((irq 0))
    (declare (type u32 irq))
    (when (and (/= (logand (kw11-lks k) +lks-ie+) 0)
               (/= (logand (kw11-lks k) +lks-mon+) 0))
      (setq irq (logior irq 1)))
    (when (and (/= (logand (kw11-pcsr k) +pcsr-ie+) 0)
               (/= (logand (kw11-pcsr k) +pcsr-done+) 0))
      (setq irq (logior irq 2)))
    (when (and (/= (logand (kw11-iccs k) +iccs-ie+) 0)
               (/= (logand (kw11-iccs k) +iccs-int+) 0))
      (setq irq (logior irq 4)))
    (setf (dev-irq k) irq))
  nil)

(defun kw11-set-freq (k cpu-hz line-hz)
  "Configure virtual CPU clock frequency CPU-HZ and mains line frequency LINE-HZ (50 or 60)."
  (declare (type kw11 k) (type u32 cpu-hz line-hz))
  (setf (kw11-cpu-hz k) (max 1 cpu-hz)
        (kw11-line-hz k) (if (= line-hz 50) 50 60))
  nil)

(defun kw11-set-todr (k val)
  "Initialise VAX TODR (10 ms ticks; 0 = invalid)."
  (declare (type kw11 k) (type u32 val))
  (setf (kw11-todr k) val)
  nil)

(defun kw11-p-step (k steps)
  "Advance KW11-P counter by STEPS pulses."
  (declare (type kw11 k) (type u64 steps))
  (when (> steps 0)
    (let* ((pcsr (kw11-pcsr k))
           (up (logbitp 5 pcsr))
           (rep (logbitp 4 pcsr))
           (cnt (kw11-pctr k))
           (left steps))
      (declare (type u16 pcsr cnt) (type u64 left))
      (loop while (> left 0) do
        (let ((dist (if up (- #x10000 cnt) (if (= cnt 0) #x10000 cnt))))
          (declare (type u64 dist))
          (if (< left dist)
              (progn
                (setq cnt (wrap 16 (if up (+ cnt left) (- cnt left)))
                      left 0))
              (progn
                (setq left (- left dist))
                (if (/= (logand (kw11-pcsr k) +pcsr-done+) 0)
                    (setf (kw11-pcsr k) (logior (kw11-pcsr k) +pcsr-err+))
                    (setf (kw11-pcsr k) (logior (kw11-pcsr k) +pcsr-done+)))
                (if rep
                    (setq cnt (kw11-pcsb k))
                    (progn
                      (setq cnt 0 left 0)
                      (setf (kw11-pcsr k) (logand (kw11-pcsr k) (logxor #xFFFF +pcsr-run+)))))))))
      (setf (kw11-pctr k) cnt)
      (kw11-refresh-irq k)))
  nil)

(defun kw11-ext-pulse (k count)
  "Inject COUNT external event pulses into KW11-P when RATE=11 and RUN=1."
  (declare (type kw11 k) (type u32 count))
  (when (and (/= (logand (kw11-pcsr k) +pcsr-run+) 0)
             (= (ldb (byte 2 1) (kw11-pcsr k)) 3))
    (kw11-p-step k count))
  nil)

(defun kw11-icr-step (k usecs)
  "Advance VAX ICR up-counter by USECS microseconds (1 MHz)."
  (declare (type kw11 k) (type u64 usecs))
  (when (> usecs 0)
    (let ((cur (kw11-icr k))
          (left usecs))
      (declare (type u32 cur) (type u64 left))
      (loop while (> left 0) do
        (let ((dist (- #x100000000 cur)))
          (declare (type u64 dist))
          (if (< left dist)
              (progn
                (setq cur (wrap 32 (+ cur left))
                      left 0))
              (progn
                (setq left (- left dist)
                      cur (kw11-nicr k))
                (if (/= (logand (kw11-iccs k) +iccs-int+) 0)
                    (setf (kw11-iccs k) (logior (kw11-iccs k) +iccs-err+))
                    (setf (kw11-iccs k) (logior (kw11-iccs k) +iccs-int+)))))))
      (setf (kw11-icr k) cur)
      (kw11-refresh-irq k)))
  nil)

;;; ---- PDP-11 KW11-L / KW11-P 16-bit register window ----------------------------------------

(defun kw11-pcsr-write (k old written)
  (declare (type kw11 k) (type u16 old written))
  ;; FIX (bit 3) single-steps counter when RUN=0
  (when (and (/= (logand written +pcsr-fix+) 0)
             (= (logand (kw11-pcsr k) +pcsr-run+) 0))
    (kw11-p-step k 1))
  ;; Rising edge on RUN clears fractional accumulator
  (when (and (= (logand old +pcsr-run+) 0)
             (/= (logand (kw11-pcsr k) +pcsr-run+) 0))
    (setf (kw11-p-acc k) 0))
  (kw11-refresh-irq k)
  nil)

(defdevice kw11 :size 16 :width 16 :order :le :lanes t :state (kw11 k :declared t) :rest 0)

(defdevreg kw11 lks  #x00 :reset #x0080
  :fields ((ie 6 1) (mon 7 1 :w0c))
  :write ((kw11-refresh-irq k)))
(defdevreg kw11 pcsr #x04
  :fields ((run 0 1) (rate 1 2) (mode 4 1) (updn 5 1) (ie 6 1) (done 7 1 :w0c) (err 15 1 :w0c))
  :write ((kw11-pcsr-write k old written)))
(defdevreg kw11 pcsb #x06
  :write ((setf (kw11-pctr k) (kw11-pcsb k))))
(defdevreg kw11 pctr #x08 :access :ro :moves t)

(define-device-access kw11)

;;; ---- VAX ICCS / NICR / ICR / TODR 32-bit register window ----------------------------------

(defun kw11-iccs-write (k written)
  (declare (type kw11 k) (type u32 written))
  (when (/= (logand written +iccs-xfr+) 0)
    (setf (kw11-icr k) (kw11-nicr k)))
  (when (and (/= (logand written +iccs-sgl+) 0)
             (= (logand (kw11-iccs k) +iccs-run+) 0))
    (kw11-icr-step k 1))
  (kw11-refresh-irq k)
  nil)

(defdevice kw11-vax :size 16 :width 32 :order :le :lanes t :state (kw11 k :declared t) :rest 0)

(defdevreg kw11-vax iccs #x00 :place (kw11-iccs k)
  :fields ((run 0 1) (ie 6 1) (int 7 1 :w1c) (err 31 1 :w1c))
  :write ((kw11-iccs-write k written)))
(defdevreg kw11-vax nicr #x04 :place (kw11-nicr k))
(defdevreg kw11-vax icr  #x08 :place (kw11-icr k) :access :ro :moves t)
(defdevreg kw11-vax todr #x0C :place (kw11-todr k) :moves t)

(define-device-access kw11-vax :read kw11-vax-read :write kw11-vax-write
  :reset kw11-vax-registers-reset)

;;; ---- Reset, tick, and IRQ predicates ------------------------------------------------------

(defun kw11-reset (k)
  (declare (type kw11 k))
  (dev-reset k)
  (kw11-registers-reset k)
  (kw11-vax-registers-reset k)
  (setf (kw11-line-acc k) 0
        (kw11-p-acc k) 0
        (kw11-icr-acc k) 0
        (kw11-todr-acc k) 0)
  (kw11-refresh-irq k)
  nil)

(defun kw11-tick (k cycles)
  "Advance KW11-L, KW11-P, VAX ICR, and VAX TODR by CYCLES of virtual CPU clock."
  (declare (type kw11 k) (type u32 cycles))
  (when (> cycles 0)
    (let ((hz (max 1 (kw11-cpu-hz k))))
      (declare (type u32 hz))
      ;; 1. Line-frequency clock (50 or 60 Hz) -> KW11-L MON and KW11-P line-rate pulses
      (let* ((lacc (+ (kw11-line-acc k) (* (kw11-line-hz k) cycles)))
             (lticks (floor lacc hz)))
        (declare (type u64 lacc lticks))
        (setf (kw11-line-acc k) (mod lacc hz))
        (when (> lticks 0)
          (setf (kw11-lks k) (logior (kw11-lks k) +lks-mon+))
          (when (and (/= (logand (kw11-pcsr k) +pcsr-run+) 0)
                     (= (ldb (byte 2 1) (kw11-pcsr k)) 2))
            (kw11-p-step k lticks))
          (kw11-refresh-irq k)))
      ;; 2. KW11-P 100 kHz / 10 kHz internal rates
      (when (/= (logand (kw11-pcsr k) +pcsr-run+) 0)
        (let ((rate (ldb (byte 2 1) (kw11-pcsr k))))
          (declare (type u32 rate))
          (when (< rate 2)
            (let* ((pfreq (if (= rate 0) 100000 10000))
                   (pacc (+ (kw11-p-acc k) (* pfreq cycles)))
                   (pticks (floor pacc hz)))
              (declare (type u32 pfreq) (type u64 pacc pticks))
              (setf (kw11-p-acc k) (mod pacc hz))
              (when (> pticks 0)
                (kw11-p-step k pticks))))))
      ;; 3. VAX ICR (1 MHz microsecond counter when ICCS.RUN=1)
      (when (/= (logand (kw11-iccs k) +iccs-run+) 0)
        (let* ((iacc (+ (kw11-icr-acc k) (* 1000000 cycles)))
               (usecs (floor iacc hz)))
          (declare (type u64 iacc usecs))
          (setf (kw11-icr-acc k) (mod iacc hz))
          (when (> usecs 0)
            (kw11-icr-step k usecs))))
      ;; 4. VAX TODR (100 Hz = 10 ms ticks while non-zero)
      (when (/= (kw11-todr k) 0)
        (let* ((tacc (+ (kw11-todr-acc k) (* 100 cycles)))
               (tticks (floor tacc hz)))
          (declare (type u64 tacc tticks))
          (setf (kw11-todr-acc k) (mod tacc hz))
          (when (> tticks 0)
            (let ((next (wrap 32 (+ (kw11-todr k) tticks))))
              (declare (type u32 next))
              (setf (kw11-todr k) (if (= next 0) 1 next))))))))
  nil)

(defun kw11-lks-irq-p (k)  (declare (type kw11 k)) (logbitp 0 (dev-irq k)))
(defun kw11-p-irq-p (k)    (declare (type kw11 k)) (logbitp 1 (dev-irq k)))
(defun kw11-iccs-irq-p (k) (declare (type kw11 k)) (logbitp 2 (dev-irq k)))
(defun kw11-irq-p (k)      (declare (type kw11 k)) (/= (dev-irq k) 0))
