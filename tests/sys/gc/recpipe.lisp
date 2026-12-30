;;;; recpipe.lisp - the write-gather pipe's native stores against the interpreter's: every store at every fill.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defconstant +wg-ring+ #x00100000)
(defconstant +wg-stores+ 9 "the program's stores, before its self-loop")

(declaim (type (simple-array u8 (256)) *seen*))
(defparameter *seen* (make-array 256 :element-type 'u8 :initial-element 0))

(defmacro pipe-program ()
  (let ((words (isa.ppc:ppu-assemble
                '((stb 6 0 3) (sth 6 0 3) (stw 6 0 3) (stfs 1 0 3) (stfd 2 0 3)
                  (psq_st 1 0 3 0 0) (psq_st 2 0 3 1 0) (stwx 7 0 3) (psq_st 1 0 3 0 1) (b 0))
                #x80010000)))
    `(progn
       ,@(loop for w in words for a from #x10000 by 4 collect `(sys.gc::gc-write32 ,a ,w)))))

(defun start (fill cr)
  "a machine with a FIFO of 4 KiB in RAM, FILL bytes in the pipe and the program's registers"
  (declare (type u32 fill) (type u16 cr))
  (sys.gc::gc-reset)
  (sys.gc::dol-boot)
  (rec-reset)
  (pipe-program)
  (sys.gc::gc-write16 #x0C000002 cr)
  (sys.gc::gc-write32 #x0C00300C +wg-ring+)
  (sys.gc::gc-write32 #x0C003010 (+ +wg-ring+ #xFE0))
  (sys.gc::gc-write32 #x0C003014 +wg-ring+)
  (dotimes (i 128) (sys.gc::gc-write8 (+ +wg-ring+ i) 0))
  (dotimes (i fill) (sys.gc::gc-write8 #x0C008000 (logand (+ i 1) #xFF)))
  (let* ((cpu sys.gc::*cpu*) (r (ppu-gpr cpu)))
    (setf (ppu-pc cpu) #x80010000 (ppu-npc cpu) #x80010000
          (aref r 3) #xCC008000 (aref r 6) #x89ABCDEF (aref r 7) #x01234567
          (aref (ppu-fpr cpu) 1) #x3FF8000000000000 (aref (ppu-ps1 cpu) 1) #x4004000000000000
          (aref (ppu-fpr cpu) 2) #x400921FB54442D18 (aref (ppu-ps1 cpu) 2) #x4005BF0A8B145769
          ;; GQR1 stores unsigned bytes: the quantized store is the interpreter's
          (aref (ppu-spr cpu) 913) 4))
  nil)

(defun run (native)
  (declare (type u8 native))
  (setq *rec-enabled* native sys.gc::*cpi* 1 sys.gc::*insns* 0 sys.gc::*gc-stop* 0
        sys.gc::*insn-limit* (+ +wg-stores+ 1))
  (sys.gc::gc-run)
  nil)

(defun interpreted-stores ()
  (let ((n 0))
    (declare (type u64 n))
    (dotimes (i (length *rec-interp-counts*))
      (setq n (+ n (aref *rec-interp-counts* i))))
    n))

(defun take ()
  "the ring, the pipe's fill and bytes, and the write pointer"
  (dotimes (i 128) (setf (aref *seen* i) (sys.gc::gc-read8 (+ +wg-ring+ i))))
  (let ((n (aref sys.gc::*wgp-count* 0)))
    (setf (aref *seen* 128) n)
    (dotimes (i 32)
      (setf (aref *seen* (+ 129 i)) (if (< i n) (aref sys.gc::*wgp-buf* i) 0))))
  (let ((wp (sys.gc::gc-read32 #x0C003014)))
    (dotimes (i 4) (setf (aref *seen* (+ 161 i)) (logand (ash wp (* i -8)) #xFF))))
  nil)

(declaim (type (simple-array u8 (256)) *kept*))
(defparameter *kept* (make-array 256 :element-type 'u8 :initial-element 0))

(define-entry main "main" ()
  (start 0 0)
  (setq *rec-enabled* 1)
  (unless (and (rec-translated-p sys.gc::*cpu*) (= *rec-gc-wgp* 1))
    (host-write-string "the pipe is not mapped") (host-newline) (return-from main 1))
  (let ((diffs 0) (left 0))
    (declare (type u32 diffs) (type u64 left))
    (dotimes (fill 32)
      (start fill 0)
      (run 0)
      (take)
      (dotimes (i 256) (setf (aref *kept* i) (aref *seen* i)))
      (start fill 0)
      (rec-reset-interp-counts)
      (run 1)
      (setq left (+ left (interpreted-stores)))
      (take)
      (dotimes (i 256)
        (when (/= (aref *seen* i) (aref *kept* i)) (setq diffs (+ diffs 1)))))
    (host-write-string "fill 0..31: diffs ") (host-write-dec diffs)
    (host-write-string ", left to the interpreter ") (host-write-dec left)
    (host-write-string " of ") (host-write-dec (* 32 +wg-stores+)) (host-newline)
    (when (/= diffs 0) (return-from main 1)))
  ;; an unconfigured FIFO: the pipe is closed and every store is the interpreter's
  (start 0 0)
  (sys.gc::gc-write32 #x0C00300C 0)
  (sys.gc::gc-write32 #x0C003010 0)
  (sys.gc::gc-write32 #x0C003014 0)
  ;; the bytes go straight to GX: zeros, its no-operation
  (let* ((cpu sys.gc::*cpu*) (r (ppu-gpr cpu)))
    (setf (aref r 6) 0 (aref r 7) 0
          (aref (ppu-fpr cpu) 1) 0 (aref (ppu-ps1 cpu) 1) 0 (aref (ppu-fpr cpu) 2) 0 (aref (ppu-ps1 cpu) 2) 0))
  (rec-reset-interp-counts)
  (run 1)
  (host-write-string "no FIFO: left to the interpreter ") (host-write-dec (interpreted-stores))
  (host-write-string " of ") (host-write-dec +wg-stores+) (host-newline)
  ;; DBAT1 narrowed to 32 MiB: MEM1 stays in both views, the window at the pipe goes
  (setf (aref (ppu-spr sys.gc::*cpu*) 538) #xC00003FF (ppu-pc sys.gc::*cpu*) #x80010000)
  (unless (and (rec-translated-p sys.gc::*cpu*) (= *rec-gc-wgp* 0))
    (host-write-string "stale DBAT") (host-newline) (return-from main 1))
  0)
