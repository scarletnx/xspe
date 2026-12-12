;;;; io.lisp - CDC Cyber 180 console/maintenance channel I/O (segment 15) and monitor syscall traps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cy180)

(defconstant +ram-bytes+  #x00040000) ; 256 KiB active physical RAM window (64 x 4 KiB pages)
(defconstant +page-size+  4096)
(defconstant +max-segs+   64)
(defconstant +max-pages+  256)
(defconstant +io-seg+     15)         ; Segment 15: console & maintenance channel MMIO
(defconstant +con-cap+    4096)

(declaim (type cy180 *cpu*)
         (type u64 *insns* *insn-limit*)
         (type u32 *slices* *slice-limit* *loaded* *con-out-len* *con-in-len* *con-in-pos*)
         (type u8 *cy180-stop* *slice-done* *con-host-echo*)
         (type (simple-array u8 (4096)) *con-out*)
         (type (simple-array u8 (1024)) *con-in*))

(defvar *cpu* (make-cy180))
(defparameter *insns* 0)
(defparameter *slices* 0)
(defparameter *insn-limit* 0)
(defparameter *slice-limit* 0)
(defparameter *cy180-stop* 0)
(defparameter *slice-done* 0)
(defparameter *loaded* 0)

(defvar *con-out* (make-array 4096 :element-type 'u8 :initial-element 0))
(defparameter *con-out-len* 0)
(defparameter *con-host-echo* 0)

(defvar *con-in* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *con-in-len* 0)
(defparameter *con-in-pos* 0)

(defun cy180-con-reset ()
  "Clear console output capture buffer."
  (setq *con-out-len* 0)
  nil)

(defun cy180-io-reset ()
  "Reset console output and input channel state."
  (setq *con-out-len* 0
        *con-in-len* 0
        *con-in-pos* 0)
  nil)

(defun cy180-con-load-bytes (buf size)
  "Load up to 1024 console input bytes from flat staging memory BUF."
  (declare (type u32 buf size))
  (let ((n (min size 1024)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *con-in* i) (mem-read 8 (+ buf i))))
    (setq *con-in-len* n
          *con-in-pos* 0))
  nil)

(defun cy180-con-emit (ch)
  "Emit one ASCII byte CH to console output buffer and optionally to host stdout."
  (declare (type u8 ch))
  (when (< *con-out-len* +con-cap+)
    (setf (aref *con-out* *con-out-len*) ch)
    (setq *con-out-len* (+ *con-out-len* 1)))
  (when (/= *con-host-echo* 0)
    (host-write-char ch))
  nil)

(defun cy180-con-getc ()
  "Read next queued console input byte, or -1 if empty."
  (if (< *con-in-pos* *con-in-len*)
      (let ((c (aref *con-in* *con-in-pos*)))
        (declare (type u8 c))
        (setq *con-in-pos* (+ *con-in-pos* 1))
        c)
      -1))

;;; ---- Segment 15 Console & Maintenance Channel MMIO ------------------------

(defun cy180-io-read (cpu off)
  "Read 32-bit console/maintenance channel register at segment 15 byte offset OFF."
  (declare (type cy180 cpu) (type u32 off))
  (case (logand off #xFF)
    (#x00 (let ((c (cy180-con-getc)))
            (if (< c 0) 0 (wrap 32 c))))
    (#x04 (logior 1 (if (< *con-in-pos* *con-in-len*) 2 0))) ; bit0=TX ready, bit1=RX ready
    (#x08 #x01800865)                                        ; Maintenance Channel: Cyber 180-865 ID
    (#x10 (logior (ash (cy180-pva-ring (cy180-p cpu)) 16)
                  (cy180-pva-seg (cy180-p cpu))))
    (t 0)))

(defun cy180-io-write (cpu off val)
  "Write 32-bit console/maintenance channel register at segment 15 byte offset OFF."
  (declare (type cy180 cpu) (type u32 off val) (ignore cpu))
  (case (logand off #xFF)
    (#x00 (cy180-con-emit (wrap 8 val)))
    (t nil))
  nil)

;;; ---- Monitor Syscall Dispatcher (SYSC trap codes 1..4) --------------------

(defun cy180-handle-trap (cpu)
  "Handle built-in Cyber 180 monitor syscalls (SYSC 1=putc, 2=puts, 3=getc, 4=exit) -> 1 if handled, 0 if unhandled."
  (declare (type cy180 cpu))
  (let ((code (cy180-exc-code cpu)))
    (declare (type u16 code))
    (case code
      (1 ; putc(X1)
       (cy180-con-emit (wrap 8 (aref (cy180-x cpu) 1)))
       (setf (cy180-exc cpu) +exc-none+
             (cy180-p cpu) (cy180-tpva cpu)
             (cy180-np cpu) (cy180-tpva cpu))
       1)
      (2 ; puts(A1, max=X1 or 256)
       (let ((pva (aref (cy180-a cpu) 1))
             (lim (let ((x1 (aref (cy180-x cpu) 1)))
                    (if (or (= x1 0) (> x1 256)) 256 (wrap 32 x1)))))
         (declare (type u64 pva) (type u32 lim))
         (setf (cy180-exc cpu) +exc-none+)
         (dotimes (i lim)
           (let ((b (isa.cy180:cy180-vmem-read8 cpu (cy180-pva-add pva i))))
             (declare (type u8 b))
             (when (or (/= (cy180-exc cpu) +exc-none+) (= b 0))
               (return))
             (cy180-con-emit b)))
         (when (= (cy180-exc cpu) +exc-none+)
           (setf (cy180-p cpu) (cy180-tpva cpu)
                 (cy180-np cpu) (cy180-tpva cpu))))
       1)
      (3 ; getc() -> X1 (-1 on EOF)
       (let ((c (cy180-con-getc)))
         (setf (aref (cy180-x cpu) 1) (if (< c 0) #xFFFFFFFFFFFFFFFF (wrap 64 c))
               (cy180-exc cpu) +exc-none+
               (cy180-p cpu) (cy180-tpva cpu)
               (cy180-np cpu) (cy180-tpva cpu)))
       1)
      (4 ; exit
       (setf (cy180-exc cpu) +exc-halt+)
       (setq *cy180-stop* 2)
       1)
      (t 0))))
