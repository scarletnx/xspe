;;;; pc11.lisp - DEC PC11 / PR11 high-speed paper-tape reader and punch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_ptr.c, PDP11/pdp11_ptp.c), [PC11] *(unverified)*,
;;;; and [PDP11PER] *(unverified)*:
;;;;   00h  PRS  Paper-Tape Reader Status (RDR-ENB 0 WO act, RIE 6, DONE 7 RO, BUSY 11 RO, ERR 15 RO)
;;;;   02h  PRB  Paper-Tape Reader Buffer (RO, read-acts: bits 7:0 byte; reading clears PRS.DONE)
;;;;   04h  PPS  Paper-Tape Punch Status (PIE 6, RDY 7 RO, ERR 15 RO)
;;;;   06h  PPB  Paper-Tape Punch Buffer (WO: bits 7:0 byte to punch)
;;;;
;;;; DEV-IRQ bits: 0 = Reader IRQ (RIE & [DONE | ERR]), 1 = Punch IRQ (PIE & [RDY | ERR]).

(in-package :dev.io.pc11)

(defconstant +pc11-buf-size+ 4096)

;; PRS bits
(defconstant +prs-enb+  #x0001)
(defconstant +prs-rie+  #x0040)
(defconstant +prs-done+ #x0080)
(defconstant +prs-busy+ #x0800)
(defconstant +prs-err+  #x8000)

;; PPS bits
(defconstant +pps-pie+  #x0040)
(defconstant +pps-rdy+  #x0080)
(defconstant +pps-err+  #x8000)

(defstruct (pc11 (:include dev) (:conc-name pc11-))
  (prs +prs-err+ :type u16)                     ; ERR=1 until reader tape attached
  (prb 0 :type u16)
  (pps +pps-rdy+ :type u16)                     ; RDY=1 at reset when punch attached
  ;; Reader tape buffer (4 KiB)
  (rdr-attached 0 :type u8)
  (rdr-buf (make-array 4096 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4096)))
  (rdr-len 0 :type u32)
  (rdr-pos 0 :type u32)
  (rdr-delay 0 :type u32)
  (rdr-timer 0 :type u32)
  ;; Punch tape buffer (4 KiB)
  (pun-attached 1 :type u8)
  (pun-buf (make-array 4096 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4096)))
  (pun-head 0 :type u32)
  (pun-cnt 0 :type u32)
  (pun-delay 0 :type u32)
  (pun-timer 0 :type u32))

(defun pc11-refresh-irq (p)
  (declare (type pc11 p))
  (let* ((prs (pc11-prs p))
         (pps (pc11-pps p))
         (r-irq (and (/= (logand prs +prs-rie+) 0)
                     (/= (logand prs (logior +prs-done+ +prs-err+)) 0)))
         (p-irq (and (/= (logand pps +pps-pie+) 0)
                     (/= (logand pps (logior +pps-rdy+ +pps-err+)) 0))))
    (declare (type u16 prs pps))
    (setf (dev-irq p) (logior (if r-irq 1 0) (if p-irq 2 0))))
  nil)

(defun pc11-set-delays (p rdr-cycles pun-cycles)
  (declare (type pc11 p) (type u32 rdr-cycles pun-cycles))
  (setf (pc11-rdr-delay p) rdr-cycles
        (pc11-pun-delay p) pun-cycles)
  nil)

(defun pc11-attach-reader (p attached)
  "Attach (1) or detach (0) paper tape in reader; resets read cursor when attaching."
  (declare (type pc11 p) (type u32 attached))
  (if (/= attached 0)
      (setf (pc11-rdr-attached p) 1
            (pc11-rdr-pos p) 0
            (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-err+)))
      (setf (pc11-rdr-attached p) 0
            (pc11-rdr-len p) 0
            (pc11-rdr-pos p) 0
            (pc11-prs p) (logior (logand (pc11-prs p) (logxor #xFFFF (logior +prs-done+ +prs-busy+)))
                                 +prs-err+)))
  (pc11-refresh-irq p)
  nil)

(defun pc11-feed-reader (p byte)
  "Append one byte to reader tape buffer -> 1 accepted, 0 full."
  (declare (type pc11 p) (type u32 byte))
  (if (>= (pc11-rdr-len p) +pc11-buf-size+)
      0
      (progn
        (setf (aref (pc11-rdr-buf p) (pc11-rdr-len p)) (wrap 8 (logand byte #xFF))
              (pc11-rdr-len p) (+ (pc11-rdr-len p) 1)
              (pc11-rdr-attached p) 1
              (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-err+)))
        (pc11-refresh-irq p)
        1)))

(defun pc11-rewind-reader (p)
  (declare (type pc11 p))
  (setf (pc11-rdr-pos p) 0)
  (when (/= (pc11-rdr-attached p) 0)
    (setf (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-err+))))
  (pc11-refresh-irq p)
  nil)

(defun pc11-reader-rem (p)
  (declare (type pc11 p))
  (if (> (pc11-rdr-len p) (pc11-rdr-pos p))
      (- (pc11-rdr-len p) (pc11-rdr-pos p))
      0))

(defun pc11-attach-punch (p attached)
  "Attach (1) or detach (0) punch paper tape."
  (declare (type pc11 p) (type u32 attached))
  (if (/= attached 0)
      (setf (pc11-pun-attached p) 1
            (pc11-pps p) (logior (logand (pc11-pps p) (logxor #xFFFF +pps-err+)) +pps-rdy+))
      (setf (pc11-pun-attached p) 0
            (pc11-pps p) (logior (logand (pc11-pps p) (logxor #xFFFF +pps-rdy+)) +pps-err+)))
  (pc11-refresh-irq p)
  nil)

(defun pc11-punch-count (p) (declare (type pc11 p)) (pc11-pun-cnt p))

(defun pc11-take-punched (p)
  "Pop oldest punched byte -> byte + 256, or 0 when empty."
  (declare (type pc11 p))
  (if (= (pc11-pun-cnt p) 0)
      0
      (let ((b (aref (pc11-pun-buf p) (pc11-pun-head p))))
        (declare (type u8 b))
        (setf (pc11-pun-head p) (logand (+ (pc11-pun-head p) 1) (- +pc11-buf-size+ 1))
              (pc11-pun-cnt p) (- (pc11-pun-cnt p) 1))
        (+ b 256))))

(defun pc11-reader-complete (p)
  (declare (type pc11 p))
  (setf (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-busy+)))
  (if (or (= (pc11-rdr-attached p) 0) (>= (pc11-rdr-pos p) (pc11-rdr-len p)))
      (setf (pc11-prs p) (logior (pc11-prs p) +prs-err+))
      (let ((b (aref (pc11-rdr-buf p) (pc11-rdr-pos p))))
        (declare (type u8 b))
        (setf (pc11-rdr-pos p) (+ (pc11-rdr-pos p) 1)
              (pc11-prb p) b
              (pc11-prs p) (logior (pc11-prs p) +prs-done+))))
  (pc11-refresh-irq p)
  nil)

(defun pc11-prs-write (p written)
  (declare (type pc11 p) (type u16 written))
  (when (/= (logand written +prs-enb+) 0)
    (setf (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-done+))
          (pc11-prb p) 0)
    (if (= (pc11-rdr-delay p) 0)
        (pc11-reader-complete p)
        (setf (pc11-prs p) (logior (pc11-prs p) +prs-busy+)
              (pc11-rdr-timer p) (pc11-rdr-delay p))))
  (pc11-refresh-irq p)
  nil)

(defun pc11-prb-read (p)
  (declare (type pc11 p))
  (let ((b (pc11-prb p)))
    (declare (type u16 b))
    (setf (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-done+)))
    (pc11-refresh-irq p)
    b))

(defun pc11-ppb-write (p written)
  (declare (type pc11 p) (type u16 written))
  (if (or (= (pc11-pun-attached p) 0) (>= (pc11-pun-cnt p) +pc11-buf-size+))
      (setf (pc11-pps p) (logior (logand (pc11-pps p) (logxor #xFFFF +pps-rdy+)) +pps-err+))
      (let ((tail (logand (+ (pc11-pun-head p) (pc11-pun-cnt p)) (- +pc11-buf-size+ 1))))
        (declare (type u32 tail))
        (setf (aref (pc11-pun-buf p) tail) (wrap 8 (logand written #xFF))
              (pc11-pun-cnt p) (+ (pc11-pun-cnt p) 1))
        (if (= (pc11-pun-delay p) 0)
            (setf (pc11-pps p) (logior (pc11-pps p) +pps-rdy+))
            (setf (pc11-pps p) (logand (pc11-pps p) (logxor #xFFFF +pps-rdy+))
                  (pc11-pun-timer p) (pc11-pun-delay p)))))
  (pc11-refresh-irq p)
  nil)

(defdevice pc11 :size 8 :width 16 :order :le :lanes t :state (pc11 p :declared t) :rest 0)

(defdevreg pc11 prs #x00 :reset #x8000
  :fields ((rie 6 1) (done 7 1 :ro) (busy 11 1 :ro) (err 15 1 :ro))
  :write ((pc11-prs-write p written)))
(defdevreg pc11 prb #x02 :access :ro :read (pc11-prb-read p) :read-acts t)
(defdevreg pc11 pps #x04 :reset #x0080
  :fields ((pie 6 1) (rdy 7 1 :ro) (err 15 1 :ro))
  :write ((pc11-refresh-irq p)))
(defdevreg pc11 ppb #x06 :access :wo :keep 0 :write ((pc11-ppb-write p written)))

(define-device-access pc11)

(defun pc11-reset (p)
  (declare (type pc11 p))
  (dev-reset p)
  (pc11-registers-reset p)
  (setf (pc11-prb p) 0
        (pc11-rdr-pos p) 0
        (pc11-rdr-timer p) 0
        (pc11-pun-head p) 0
        (pc11-pun-cnt p) 0
        (pc11-pun-timer p) 0)
  (when (/= (pc11-rdr-attached p) 0)
    (setf (pc11-prs p) (logand (pc11-prs p) (logxor #xFFFF +prs-err+))))
  (when (= (pc11-pun-attached p) 0)
    (setf (pc11-pps p) (logior (logand (pc11-pps p) (logxor #xFFFF +pps-rdy+)) +pps-err+)))
  (pc11-refresh-irq p)
  nil)

(defun pc11-tick (p cycles)
  (declare (type pc11 p) (type u32 cycles))
  (when (> cycles 0)
    (when (> (pc11-rdr-timer p) 0)
      (if (> (pc11-rdr-timer p) cycles)
          (setf (pc11-rdr-timer p) (- (pc11-rdr-timer p) cycles))
          (progn
            (setf (pc11-rdr-timer p) 0)
            (pc11-reader-complete p))))
    (when (> (pc11-pun-timer p) 0)
      (if (> (pc11-pun-timer p) cycles)
          (setf (pc11-pun-timer p) (- (pc11-pun-timer p) cycles))
          (progn
            (setf (pc11-pun-timer p) 0
                  (pc11-pps p) (logior (pc11-pps p) +pps-rdy+))
            (pc11-refresh-irq p)))))
  nil)

(defun pc11-reader-irq-p (p) (declare (type pc11 p)) (logbitp 0 (dev-irq p)))
(defun pc11-punch-irq-p (p)  (declare (type pc11 p)) (logbitp 1 (dev-irq p)))
(defun pc11-irq-p (p)        (declare (type pc11 p)) (/= (dev-irq p) 0))
