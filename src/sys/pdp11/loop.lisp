;;;; loop.lisp - DEC PDP-11 image loader, power-on reset, and instruction step loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pdp11)

(defconstant +stop-none+ 0)
(defconstant +stop-halt+ 1)
(defconstant +stop-wait+ 2)
(defconstant +stop-refused+ 3)

(defconstant +ram-max+ #x400000)         ; 4 MiB (22-bit PDP-11 physical space)
(defconstant +iopage-size+ #x2000)       ; 8 KiB UNIBUS/Q-bus I/O page
(defconstant +frame-insns+ 50000)

(declaim (type pdp11 *cpu*)
         (type u64 *ticks* *insns* *frames* *unmapped*)
         (type u32 *ram-bytes* *last-resets*)
         (type u16 *entry*)
         (type u8 *stop-why*))
(defvar *cpu* (make-pdp11))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *unmapped* 0)
(defparameter *ram-bytes* #x3FE000)
(defparameter *last-resets* 0)
(defparameter *entry* #o1000)
(defparameter *stop-why* +stop-none+)

(defun pdp11-clock-usec ()
  "Elapsed virtual machine time in microseconds."
  (let ((hz (max 1 (pdp11-cpu-hz))))
    (declare (type u32 hz))
    (floor (* *ticks* 1000000) hz)))

(defun pdp11-load-image (arg)
  "Load a PDP-11 a.out (#o407/#o410/#o411) or raw flat binary from CLI argument ARG -> fmt-ok or error."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0) (return-from pdp11-load-image fmt-e-io))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (<= size 0) (> size +ram-max+))
        (host-file-close h)
        (return-from pdp11-load-image fmt-e-space))
      (let* ((sz (wrap 32 size))
             (ea (stage-alloc sz)))
        (declare (type u32 sz ea))
        (host-file-read h 0 ea sz)
        (host-file-close h)
        (let ((magic (if (>= sz 16) (mem-read 16 ea :le) 0)))
          (declare (type u16 magic))
          (if (and (>= sz 16) (or (= magic #o407) (= magic #o410) (= magic #o411)))
              ;; PDP-11 Unix a.out header: magic, tsize, dsize, bsize, syms, entry, unused, reloc
              (let ((tsize (mem-read 16 (+ ea 2) :le))
                    (dsize (mem-read 16 (+ ea 4) :le))
                    (ent (mem-read 16 (+ ea 10) :le)))
                (declare (type u16 tsize dsize ent))
                (let ((body (min (+ tsize dsize) (- sz 16))))
                  (declare (type u32 body))
                  (dotimes (i body)
                    (mem-write 8 i (mem-read 8 (+ ea 16 i)))))
                (setq *entry* ent))
              ;; Raw flat binary loaded at *entry*
              (let ((base *entry*)
                    (lim (min sz (- (pdp11-max-ram-bytes) *entry*))))
                (declare (type u32 base lim))
                (dotimes (i lim)
                  (mem-write 8 (wrap 32 (+ base i)) (mem-read 8 (+ ea i)))))))))
    fmt-ok))

(defun pdp11-power-on ()
  "Reset the PDP-11 CPU and all attached UNIBUS/Q-bus/MASSBUS peripherals."
  (setq *ram-bytes* (pdp11-max-ram-bytes)
        *ticks* 0
        *insns* 0
        *frames* 0
        *unmapped* 0
        *stop-why* +stop-none+
        *last-resets* 0)
  (pdp11-board-reset)
  (pdp11-start-cpu *cpu* *entry* #o776)
  (setf (pdp11-resets *cpu*) 0)
  nil)

(defun pdp11-step-one ()
  "Execute one PDP-11 instruction, servicing RESET and polling bus interrupts."
  (pdp11-board-poll-irq)
  (pdp11-step-cpu *cpu*)
  (let ((rst (pdp11-resets *cpu*)))
    (declare (type u32 rst))
    (when (/= rst *last-resets*)
      (setq *last-resets* rst)
      (pdp11-board-reset)))
  (setq *insns* (wrap 64 (+ *insns* 1))
        *ticks* (wrap 64 (+ *ticks* 4)))
  (let ((st (pdp11-stop *cpu*)))
    (declare (type u8 st))
    (cond
      ((= st 2) (setq *stop-why* +stop-halt+))
      ((= st 3) (setq *stop-why* +stop-refused+))))
  nil)

(defun pdp11-run-frame ()
  "Execute one frame slice of PDP-11 instructions and tick board peripherals."
  (dotimes (i +frame-insns+)
    (when (/= *stop-why* +stop-none+) (return))
    (pdp11-step-one)
    (when (= (logand i #xFF) #xFF)
      (pdp11-board-tick 256)))
  (setq *frames* (wrap 64 (+ *frames* 1)))
  *stop-why*)
