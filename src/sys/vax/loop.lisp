;;;; loop.lisp - DEC VAX ROM/image loader, power-on reset, and instruction step loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vax)

(defconstant +stop-none+ 0)
(defconstant +stop-halt+ 1)
(defconstant +stop-refused+ 2)

(defconstant +ram-max+ #x10000000)       ; 256 MiB max VAX RAM
(defconstant +rom-mem+ #x20040000)       ; VAX console boot ROM aperture
(defconstant +rom-max+ #x00080000)       ; 512 KiB ROM capacity
(defconstant +frame-insns+ 100000)

(declaim (type vax *cpu*)
         (type u64 *ticks* *insns* *frames* *unmapped*)
         (type u32 *ram-bytes* *rom-bytes* *entry* *last-halts*)
         (type u8 *stop-why*))
(defvar *cpu* (make-vax))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *unmapped* 0)
(defparameter *ram-bytes* #x04000000)    ; 64 MiB default (MicroVAX 3900)
(defparameter *rom-bytes* 0)
(defparameter *entry* 0)
(defparameter *last-halts* 0)
(defparameter *stop-why* +stop-none+)

(defun vax-clock-usec ()
  "Elapsed virtual machine time in microseconds."
  (let ((hz (max 1 (vax-cpu-hz))))
    (declare (type u32 hz))
    (floor (* *ticks* 1000000) hz)))

(defun vax-load-rom (arg)
  "Load a VAX boot ROM image (for example ka655x.bin or ka780.bin) at +ROM-MEM+ -> fmt-ok or error."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0) (return-from vax-load-rom fmt-e-io))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (<= size 0) (> size +rom-max+))
        (host-file-close h)
        (return-from vax-load-rom fmt-e-space))
      (let* ((sz (wrap 32 size))
             (ea (stage-alloc sz)))
        (declare (type u32 sz ea))
        (host-file-read h 0 ea sz)
        (host-file-close h)
        (dotimes (i sz)
          (mem-write 8 (+ +rom-mem+ i) (mem-read 8 (+ ea i))))
        (setq *rom-bytes* sz)
        (when (= *entry* 0)
          (setq *entry* +rom-mem+))))
    fmt-ok))

(defun vax-load-image (arg)
  "Load a VAX ELF32 (little-endian) or flat binary image into RAM -> fmt-ok or error."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0) (return-from vax-load-image fmt-e-io))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (<= size 0) (> size +ram-max+))
        (host-file-close h)
        (return-from vax-load-image fmt-e-space))
      (let* ((sz (wrap 32 size))
             (ea (stage-alloc sz)))
        (declare (type u32 sz ea))
        (host-file-read h 0 ea sz)
        (host-file-close h)
        (if (and (>= sz 52) (= (mem-read 32 ea :le) #x464C457F))
            ;; Little-endian ELF32 program headers
            (let ((ent (mem-read 32 (+ ea 24) :le))
                  (phoff (mem-read 32 (+ ea 28) :le))
                  (phentsize (mem-read 16 (+ ea 42) :le))
                  (phnum (mem-read 16 (+ ea 44) :le)))
              (declare (type u32 ent phoff) (type u16 phentsize phnum))
              (dotimes (i phnum)
                (let ((ph (+ ea phoff (* i phentsize))))
                  (declare (type u32 ph))
                  (when (= (mem-read 32 ph :le) 1)
                    (let ((off (mem-read 32 (+ ph 4) :le))
                          (paddr (logand (mem-read 32 (+ ph 12) :le) #x3FFFFFFF))
                          (filesz (mem-read 32 (+ ph 16) :le))
                          (memsz (mem-read 32 (+ ph 20) :le)))
                      (declare (type u32 off paddr filesz memsz))
                      (dotimes (k filesz)
                        (when (< (+ off k) sz)
                          (mem-write 8 (wrap 32 (+ paddr k)) (mem-read 8 (+ ea off k)))))
                      (when (> memsz filesz)
                        (dotimes (k (- memsz filesz))
                          (mem-write 8 (wrap 32 (+ paddr filesz k)) 0)))))))
              (setq *entry* ent))
            ;; Flat binary loaded at *entry*
            (let ((base *entry*)
                  (lim (min sz (vax-max-ram-bytes))))
              (declare (type u32 base lim))
              (dotimes (i lim)
                (mem-write 8 (wrap 32 (+ base i)) (mem-read 8 (+ ea i))))))))
    fmt-ok))

(defun vax-power-on ()
  "Reset the VAX CPU and all attached system bus, UNIBUS/Q-bus, MASSBUS and SCSI peripherals."
  (setq *ram-bytes* (vax-max-ram-bytes)
        *ticks* 0
        *insns* 0
        *frames* 0
        *unmapped* 0
        *stop-why* +stop-none+
        *last-halts* 0)
  (vax-board-reset)
  (vax-reset *cpu* *entry* #x00000200)
  nil)

(defun vax-step-one ()
  "Execute one VAX instruction and poll attached bus interrupts."
  (vax-board-poll-irq)
  (vax-step-cpu *cpu*)
  (setq *insns* (wrap 64 (+ *insns* 1))
        *ticks* (wrap 64 (+ *ticks* 4)))
  (let ((st (vax-stop *cpu*)))
    (declare (type u8 st))
    (cond
      ((= st 1) (setq *stop-why* +stop-halt+))
      ((= st 2) (setq *stop-why* +stop-refused+))))
  nil)

(defun vax-run-frame ()
  "Execute one frame slice of VAX instructions and tick board peripherals."
  (dotimes (i +frame-insns+)
    (when (/= *stop-why* +stop-none+) (return))
    (vax-step-one)
    (when (= (logand i #xFF) #xFF)
      (vax-board-tick 256)))
  (setq *frames* (wrap 64 (+ *frames* 1)))
  *stop-why*)
