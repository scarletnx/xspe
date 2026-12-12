;;;; mem.lisp - CDC Cyber 180 segmented 48-bit PVA MMU, ring brackets, and 4 KiB page tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates 48-bit Process Virtual Addresses (4-bit Ring | 12-bit Segment | 32-bit Offset)
;;;; through Segment Descriptors and a 4 KiB Page Table into physical memory [0 .. +ram-bytes+-1],
;;;; enforcing ring brackets (lower ring number = higher privilege; monitor state bypasses ring
;;;; checks) and raising +exc-seg-fault+ or +exc-prot-fault+ with tpva set on violations.

(in-package :sys.cy180)

(declaim (type (simple-array u8 (64)) *seg-valid* *seg-r-ring* *seg-w-ring* *seg-x-ring*)
         (type (simple-array u32 (64)) *seg-limit* *seg-pt-base*)
         (type (simple-array u8 (256)) *pt-valid* *pt-writable*)
         (type (simple-array u32 (256)) *pt-paddr*))

(defvar *seg-valid*    (make-array 64 :element-type 'u8 :initial-element 0))
(defvar *seg-r-ring*   (make-array 64 :element-type 'u8 :initial-element 0))
(defvar *seg-w-ring*   (make-array 64 :element-type 'u8 :initial-element 0))
(defvar *seg-x-ring*   (make-array 64 :element-type 'u8 :initial-element 0))
(defvar *seg-limit*    (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *seg-pt-base*  (make-array 64 :element-type 'u32 :initial-element 0))

(defvar *pt-valid*     (make-array 256 :element-type 'u8 :initial-element 0))
(defvar *pt-writable*  (make-array 256 :element-type 'u8 :initial-element 0))
(defvar *pt-paddr*     (make-array 256 :element-type 'u32 :initial-element 0))

(defun cy180-phys-read8 (pa)
  (declare (type u32 pa))
  (if (< pa +ram-bytes+) (mem-read 8 pa) 0))

(defun cy180-phys-write8 (pa v)
  (declare (type u32 pa) (type u8 v))
  (when (< pa +ram-bytes+) (mem-write 8 pa v))
  nil)

(defun cy180-phys-read64 (pa)
  (declare (type u32 pa))
  (if (<= (+ pa 8) +ram-bytes+) (mem-read 64 pa :be) 0))

(defun cy180-phys-write64 (pa v)
  (declare (type u32 pa) (type u64 v))
  (when (<= (+ pa 8) +ram-bytes+) (mem-write 64 pa v :be))
  nil)

(defun cy180-map-page (pt-idx paddr writable)
  "Install one 4 KiB page-table entry PT-IDX -> physical page PADDR."
  (declare (type u32 pt-idx paddr) (type u8 writable))
  (when (< pt-idx +max-pages+)
    (setf (aref *pt-valid* pt-idx) 1
          (aref *pt-paddr* pt-idx) (logand paddr #xFFFFF000)
          (aref *pt-writable* pt-idx) (logand writable 1)))
  nil)

(defun cy180-map-seg (seg limit pt-base r-ring w-ring x-ring)
  "Configure segment descriptor SEG with byte LIMIT, page-table base PT-BASE, and R/W/X ring brackets."
  (declare (type u32 seg limit pt-base) (type u8 r-ring w-ring x-ring))
  (when (< seg +max-segs+)
    (setf (aref *seg-valid* seg) 1
          (aref *seg-limit* seg) limit
          (aref *seg-pt-base* seg) pt-base
          (aref *seg-r-ring* seg) (logand r-ring 15)
          (aref *seg-w-ring* seg) (logand w-ring 15)
          (aref *seg-x-ring* seg) (logand x-ring 15)))
  nil)

(defun cy180-mmu-reset ()
  "Clear segment/page tables and install the default Cyber 180 virtual-state segment map:
   Seg 0 (64 KiB code, R=15 W=1 X=15), Seg 1 (64 KiB data/stack, R=15 W=15 X=1),
   Seg 2 (64 KiB high data, R=15 W=15 X=1), Seg 3 (16 KiB monitor-only, R=1 W=1 X=1),
   Seg 15 (4 KiB console/maintenance MMIO, R=15 W=15 X=0)."
  (dotimes (s +max-segs+)
    (setf (aref *seg-valid* s) 0
          (aref *seg-limit* s) 0
          (aref *seg-pt-base* s) 0
          (aref *seg-r-ring* s) 0
          (aref *seg-w-ring* s) 0
          (aref *seg-x-ring* s) 0))
  (dotimes (p +max-pages+)
    (setf (aref *pt-valid* p) 0
          (aref *pt-writable* p) 0
          (aref *pt-paddr* p) 0))
  ;; Seg 0: 16 pages at physical 0x00000..0x0FFFF (PT 0..15)
  (cy180-map-seg 0 #x10000 0 15 1 15)
  (dotimes (i 16) (cy180-map-page i (* i +page-size+) 1))
  ;; Seg 1: 16 pages at physical 0x10000..0x1FFFF (PT 16..31)
  (cy180-map-seg 1 #x10000 16 15 15 1)
  (dotimes (i 16) (cy180-map-page (+ 16 i) (+ #x10000 (* i +page-size+)) 1))
  ;; Seg 2: 16 pages at physical 0x20000..0x2FFFF (PT 32..47)
  (cy180-map-seg 2 #x10000 32 15 15 1)
  (dotimes (i 16) (cy180-map-page (+ 32 i) (+ #x20000 (* i +page-size+)) 1))
  ;; Seg 3: 4 pages at physical 0x30000..0x33FFF (PT 48..51, monitor Ring 1 only)
  (cy180-map-seg 3 #x04000 48 1 1 1)
  (dotimes (i 4) (cy180-map-page (+ 48 i) (+ #x30000 (* i +page-size+)) 1))
  ;; Seg 15: 4 KiB Console / Maintenance Channel MMIO
  (cy180-map-seg +io-seg+ #x1000 60 15 15 0)
  (cy180-map-page 60 #x3F000 1)
  nil)

(defun cy180-translate (cpu pva write-p)
  "Translate 48-bit PVA for read (WRITE-P=0) or write (WRITE-P=1) -> physical byte address,
   or #xFFFFFFFF on fault (raising +exc-seg-fault+ or +exc-prot-fault+ and setting tpva)."
  (declare (type cy180 cpu) (type u64 pva) (type u8 write-p))
  (let* ((pva-ring (cy180-pva-ring pva))
         (cur-ring (cy180-pva-ring (cy180-p cpu)))
         (eff-ring (if (> pva-ring cur-ring) pva-ring cur-ring))
         (seg (cy180-pva-seg pva))
         (off (cy180-pva-off pva))
         (mon (cy180-mon cpu)))
    (declare (type u8 pva-ring cur-ring eff-ring mon) (type u32 seg off))
    (cond
      ((or (>= seg +max-segs+) (= (aref *seg-valid* seg) 0) (>= off (aref *seg-limit* seg)))
       (setf (cy180-tpva cpu) (wrap 48 pva)
             (cy180-exc cpu) +exc-seg-fault+)
       #xFFFFFFFF)
      ((and (= mon 0)
            (if (/= write-p 0)
                (> eff-ring (aref *seg-w-ring* seg))
                (> eff-ring (aref *seg-r-ring* seg))))
       (setf (cy180-tpva cpu) (wrap 48 pva)
             (cy180-exc cpu) +exc-prot-fault+)
       #xFFFFFFFF)
      (t
       (let ((pt-idx (+ (aref *seg-pt-base* seg) (ash off -12))))
         (declare (type u32 pt-idx))
         (cond
           ((or (>= pt-idx +max-pages+) (= (aref *pt-valid* pt-idx) 0))
            (setf (cy180-tpva cpu) (wrap 48 pva)
                  (cy180-exc cpu) +exc-seg-fault+)
            #xFFFFFFFF)
           ((and (/= write-p 0) (= mon 0) (= (aref *pt-writable* pt-idx) 0))
            (setf (cy180-tpva cpu) (wrap 48 pva)
                  (cy180-exc cpu) +exc-prot-fault+)
            #xFFFFFFFF)
           (t
            (logior (aref *pt-paddr* pt-idx) (logand off #xFFF)))))))))

;;; ---- Override :isa.cy180 notinline virtual-memory hooks -------------------

(defun isa.cy180::cy180-vmem-read8 (cpu pva)
  (declare (type cy180 cpu) (type u64 pva))
  (let ((pa (cy180-translate cpu pva 0)))
    (declare (type u32 pa))
    (cond ((= pa #xFFFFFFFF) 0)
          ((= (cy180-pva-seg pva) +io-seg+)
           (wrap 8 (cy180-io-read cpu (cy180-pva-off pva))))
          (t (cy180-phys-read8 pa)))))

(defun isa.cy180::cy180-vmem-read16 (cpu pva)
  (declare (type cy180 cpu) (type u64 pva))
  (if (= (cy180-pva-seg pva) +io-seg+)
      (let ((pa (cy180-translate cpu pva 0)))
        (declare (type u32 pa))
        (if (= pa #xFFFFFFFF) 0 (wrap 16 (cy180-io-read cpu (cy180-pva-off pva)))))
      (let* ((b0 (isa.cy180::cy180-vmem-read8 cpu pva))
             (b1 (if (= (cy180-exc cpu) 0)
                     (isa.cy180::cy180-vmem-read8 cpu (cy180-pva-add pva 1))
                     0)))
        (logior (ash b0 8) b1))))

(defun isa.cy180::cy180-vmem-read32 (cpu pva)
  (declare (type cy180 cpu) (type u64 pva))
  (if (= (cy180-pva-seg pva) +io-seg+)
      (let ((pa (cy180-translate cpu pva 0)))
        (declare (type u32 pa))
        (if (= pa #xFFFFFFFF) 0 (cy180-io-read cpu (cy180-pva-off pva))))
      (let* ((h0 (isa.cy180::cy180-vmem-read16 cpu pva))
             (h1 (if (= (cy180-exc cpu) 0)
                     (isa.cy180::cy180-vmem-read16 cpu (cy180-pva-add pva 2))
                     0)))
        (logior (ash h0 16) h1))))

(defun isa.cy180::cy180-vmem-read64 (cpu pva)
  (declare (type cy180 cpu) (type u64 pva))
  (let* ((w0 (isa.cy180::cy180-vmem-read32 cpu pva))
         (w1 (if (= (cy180-exc cpu) 0)
                 (isa.cy180::cy180-vmem-read32 cpu (cy180-pva-add pva 4))
                 0)))
    (logior (ash w0 32) w1)))

(defun isa.cy180::cy180-vmem-write8 (cpu pva val)
  (declare (type cy180 cpu) (type u64 pva) (type u8 val))
  (let ((pa (cy180-translate cpu pva 1)))
    (declare (type u32 pa))
    (unless (= pa #xFFFFFFFF)
      (if (= (cy180-pva-seg pva) +io-seg+)
          (cy180-io-write cpu (cy180-pva-off pva) val)
          (cy180-phys-write8 pa val))))
  nil)

(defun isa.cy180::cy180-vmem-write16 (cpu pva val)
  (declare (type cy180 cpu) (type u64 pva) (type u16 val))
  (if (= (cy180-pva-seg pva) +io-seg+)
      (let ((pa (cy180-translate cpu pva 1)))
        (declare (type u32 pa))
        (unless (= pa #xFFFFFFFF)
          (cy180-io-write cpu (cy180-pva-off pva) val)))
      (progn
        (isa.cy180::cy180-vmem-write8 cpu pva (ldb (byte 8 8) val))
        (when (= (cy180-exc cpu) 0)
          (isa.cy180::cy180-vmem-write8 cpu (cy180-pva-add pva 1) (ldb (byte 8 0) val)))))
  nil)

(defun isa.cy180::cy180-vmem-write32 (cpu pva val)
  (declare (type cy180 cpu) (type u64 pva) (type u32 val))
  (if (= (cy180-pva-seg pva) +io-seg+)
      (let ((pa (cy180-translate cpu pva 1)))
        (declare (type u32 pa))
        (unless (= pa #xFFFFFFFF)
          (cy180-io-write cpu (cy180-pva-off pva) val)))
      (progn
        (isa.cy180::cy180-vmem-write16 cpu pva (ldb (byte 16 16) val))
        (when (= (cy180-exc cpu) 0)
          (isa.cy180::cy180-vmem-write16 cpu (cy180-pva-add pva 2) (ldb (byte 16 0) val)))))
  nil)

(defun isa.cy180::cy180-vmem-write64 (cpu pva val)
  (declare (type cy180 cpu) (type u64 pva) (type u64 val))
  (isa.cy180::cy180-vmem-write32 cpu pva (ldb (byte 32 32) val))
  (when (= (cy180-exc cpu) 0)
    (isa.cy180::cy180-vmem-write32 cpu (cy180-pva-add pva 4) (ldb (byte 32 0) val)))
  nil)
