;;;; mem.lisp - CDC Cyber 205 bit-addressed 64-bit word memory and 4 KiB virtual page table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates virtual byte addresses (derived from 48-bit bit addresses >> 3) through a
;;;; 256-entry 4 KiB page table into physical RAM [0 .. +ram-bytes+-1] or Station Processor
;;;; Channel MMIO (virtual page 240 = byte 0xF0000..0xF0FFF). Unmapped pages raise
;;;; +exc-page-fault+; writes to read-only pages in job mode (mon=0) raise +exc-prot-fault+.

(in-package :sys.cy205)

(declaim (type (simple-array u8 (256)) *pt-valid* *pt-writable*)
         (type (simple-array u32 (256)) *pt-paddr*))

(defvar *pt-valid*    (make-array 256 :element-type 'u8 :initial-element 0))
(defvar *pt-writable* (make-array 256 :element-type 'u8 :initial-element 0))
(defvar *pt-paddr*    (make-array 256 :element-type 'u32 :initial-element 0))

(defun cy205-phys-word (word-idx)
  "Read 64-bit big-endian physical memory word WORD-IDX (0..32767)."
  (declare (type u32 word-idx))
  (if (< word-idx +ram-words+) (mem-read 64 (* word-idx 8) :be) 0))

(defun cy205-set-phys-word (word-idx val)
  "Write 64-bit big-endian physical memory word WORD-IDX (0..32767)."
  (declare (type u32 word-idx) (type u64 val))
  (when (< word-idx +ram-words+) (mem-write 64 (* word-idx 8) val :be))
  nil)

(defun cy205-map-page (vpage paddr writable)
  "Map 4 KiB virtual page VPAGE (0..255) to physical page PADDR with WRITABLE flag."
  (declare (type u32 vpage paddr) (type u8 writable))
  (when (< vpage +max-vpages+)
    (setf (aref *pt-valid* vpage) 1
          (aref *pt-paddr* vpage) (logand paddr #xFFFFF000)
          (aref *pt-writable* vpage) (logand writable 1)))
  nil)

(defun cy205-unmap-page (vpage)
  "Invalidate virtual page VPAGE."
  (declare (type u32 vpage))
  (when (< vpage +max-vpages+)
    (setf (aref *pt-valid* vpage) 0
          (aref *pt-writable* vpage) 0
          (aref *pt-paddr* vpage) 0))
  nil)

(defun cy205-mmu-reset ()
  "Clear page table and install default identity mapping for pages 0..63 (256 KiB RAM)
   plus Station Processor Channel MMIO on virtual page 240 (0xF0000)."
  (dotimes (vp +max-vpages+)
    (setf (aref *pt-valid* vp) 0
          (aref *pt-writable* vp) 0
          (aref *pt-paddr* vp) 0))
  (dotimes (i 64)
    (cy205-map-page i (* i +page-size+) 1))
  (cy205-map-page +io-vpage+ +io-byte-base+ 1)
  nil)

(defun cy205-translate (cpu byte-addr write-p)
  "Translate virtual BYTE-ADDR for read (0) or write (1) -> physical byte address,
   or #xFFFFFFFF on fault (raising +exc-page-fault+ or +exc-prot-fault+ with faddr set)."
  (declare (type cy200 cpu) (type u64 byte-addr) (type u8 write-p))
  (let* ((vp (ash byte-addr -12))
         (off (logand byte-addr #xFFF)))
    (declare (type u64 vp) (type u32 off))
    (cond
      ((or (>= vp +max-vpages+) (= (aref *pt-valid* (wrap 32 vp)) 0))
       (setf (cy200-faddr cpu) (wrap 48 (ash byte-addr 3))
             (cy200-exc cpu) +exc-page-fault+)
       #xFFFFFFFF)
      ((and (/= write-p 0) (= (cy200-mon cpu) 0) (= (aref *pt-writable* (wrap 32 vp)) 0))
       (setf (cy200-faddr cpu) (wrap 48 (ash byte-addr 3))
             (cy200-exc cpu) +exc-prot-fault+)
       #xFFFFFFFF)
      (t
       (logior (aref *pt-paddr* (wrap 32 vp)) off)))))

;;; ---- Override :isa.cy200 notinline virtual-memory hooks -------------------

(defun isa.cy200::cy200-vmem-read8 (cpu byte-addr)
  (declare (type cy200 cpu) (type u64 byte-addr))
  (let ((pa (cy205-translate cpu byte-addr 0)))
    (declare (type u32 pa))
    (cond ((= pa #xFFFFFFFF) 0)
          ((= (ash byte-addr -12) +io-vpage+)
           (wrap 8 (cy205-io-read cpu (logand pa #xFFF))))
          ((< pa +ram-bytes+) (mem-read 8 pa))
          (t 0))))

(defun isa.cy200::cy200-vmem-read32 (cpu byte-addr)
  (declare (type cy200 cpu) (type u64 byte-addr))
  (let ((pa (cy205-translate cpu byte-addr 0)))
    (declare (type u32 pa))
    (cond ((= pa #xFFFFFFFF) 0)
          ((= (ash byte-addr -12) +io-vpage+)
           (cy205-io-read cpu (logand pa #xFFF)))
          ((<= (+ pa 4) +ram-bytes+) (mem-read 32 pa :be))
          (t 0))))

(defun isa.cy200::cy200-vmem-read64 (cpu byte-addr)
  (declare (type cy200 cpu) (type u64 byte-addr))
  (let ((pa (cy205-translate cpu byte-addr 0)))
    (declare (type u32 pa))
    (cond ((= pa #xFFFFFFFF) 0)
          ((= (ash byte-addr -12) +io-vpage+)
           (wrap 64 (cy205-io-read cpu (logand pa #xFFF))))
          ((<= (+ pa 8) +ram-bytes+) (mem-read 64 pa :be))
          (t 0))))

(defun isa.cy200::cy200-vmem-write8 (cpu byte-addr val)
  (declare (type cy200 cpu) (type u64 byte-addr) (type u8 val))
  (let ((pa (cy205-translate cpu byte-addr 1)))
    (declare (type u32 pa))
    (unless (= pa #xFFFFFFFF)
      (cond ((= (ash byte-addr -12) +io-vpage+)
             (cy205-io-write cpu (logand pa #xFFF) val))
            ((< pa +ram-bytes+) (mem-write 8 pa val)))))
  nil)

(defun isa.cy200::cy200-vmem-write32 (cpu byte-addr val)
  (declare (type cy200 cpu) (type u64 byte-addr) (type u32 val))
  (let ((pa (cy205-translate cpu byte-addr 1)))
    (declare (type u32 pa))
    (unless (= pa #xFFFFFFFF)
      (cond ((= (ash byte-addr -12) +io-vpage+)
             (cy205-io-write cpu (logand pa #xFFF) val))
            ((<= (+ pa 4) +ram-bytes+) (mem-write 32 pa val :be)))))
  nil)

(defun isa.cy200::cy200-vmem-write64 (cpu byte-addr val)
  (declare (type cy200 cpu) (type u64 byte-addr) (type u64 val))
  (let ((pa (cy205-translate cpu byte-addr 1)))
    (declare (type u32 pa))
    (unless (= pa #xFFFFFFFF)
      (cond ((= (ash byte-addr -12) +io-vpage+)
             (cy205-io-write cpu (logand pa #xFFF) (wrap 32 val)))
            ((<= (+ pa 8) +ram-bytes+) (mem-write 64 pa val :be)))))
  nil)
