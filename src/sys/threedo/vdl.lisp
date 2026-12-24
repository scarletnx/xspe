;;;; vdl.lisp - 3DO Video Display List (VDL) parser and CLUT; the dot itself is src/isa/vdl's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports:
;;;; - Direct 320x240 linear 16-bit RGB555 (0RRRRRGGGGGBBBBB) from VRAM ($00200000) or VDLPTR
;;;; - VDL chain mode (DISPCTL bit 1 = 1 or MCTL bit 5 = 1 with VDLPTR != 0):
;;;;     word 0 (DMA_CTRL): bits 8..0 = line count, bits 14..9 = extra command words,
;;;;                        bit 17 = use current FB, bit 23 = LRFORM (2-row interleaved)
;;;;     word 1 (CUR_FB):   framebuffer physical address in DRAM/VRAM
;;;;     word 2 (PREV_FB):  previous framebuffer address
;;;;     word 3 (NEXT_VDL): next VDL physical address (0 terminates)
;;;;     command words:
;;;;       bit 31 = 0:         CLUT load (bits 28..24 index, 23..16 R, 15..8 G, 7..0 B)
;;;;       bits 31..29 = #b110: background colour (#x00RRGGBB in bits 23..0)

(in-package :sys.threedo)

(declaim (type (simple-array u8 (32)) *vdl-clut-r* *vdl-clut-g* *vdl-clut-b*)
         (type u32 *vdl-bg-rgb*))

(defparameter *vdl-clut-r* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *vdl-clut-g* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *vdl-clut-b* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *vdl-bg-rgb* 0)

;; The picture is 320 x 240, made when a frame ends: VDL-RENDER-FRAME walks the display list and says of each line what its
;; kind and its bytes' address are, and the line is made (LIB:DEFINE-PICTURE-ROWS). The colour table changes between the
;; list's entries, so its writer marks it; DRAM and VRAM stay as they are while a picture is made.

(declaim (type (simple-array u8 (1)) *vdl-clut-marks*)
         (type u32 *line-kind* *line-addr*))
(defparameter *vdl-clut-marks* (make-array 1 :element-type 'u8 :initial-element 0))
(defparameter *line-kind* 0)
(defparameter *line-addr* 0)

(defun vdl-set-clut (i r g b)
  (declare (type u32 i) (type u8 r g b))
  (setf (aref *vdl-clut-r* i) r (aref *vdl-clut-g* i) g (aref *vdl-clut-b* i) b)
  (mark-picture-page *vdl-clut-marks* 32 i)
  nil)

(defun vdl-clut-entry (i)
  (declare (type u32 i))
  (logior (ash (aref *vdl-clut-r* i) 16) (ash (aref *vdl-clut-g* i) 8) (aref *vdl-clut-b* i)))

(defun vdl-line-seen-p (p)
  "may the line that begins read page P of the memory, 4 KiB"
  (declare (type u32 p))
  (let ((bytes (cond ((= *line-kind* isa.vdl:+linear+) 640) ((>= *line-kind* isa.vdl:+top+) 1280) (t 0))))
    (declare (type u32 bytes))
    (and (> bytes 0)
         ;; the line's bytes are at most a page: it lies in the page of its first byte and of its last, which may be a
         ;; page past 4 GiB, at the start
         (or (= p (ash *line-addr* -12))
             (= p (ash (logand (+ *line-addr* bytes -1) #xFFFFFFFF) -12))))))

(define-picture-rows vdl-rows
  :isa isa.vdl:screen :step isa.vdl:screen-step :state (isa.vdl:make-screen)
  :size (320 240) :x isa.vdl::x :y isa.vdl::y :colour isa.vdl::rgb
  :program (2 k (isa.vdl:screen-insn k *line-kind*))
  :values ((isa.vdl::kind *line-kind*) (isa.vdl::addr *line-addr*) (isa.vdl::bg *vdl-bg-rgb*))
  :memories ((isa.vdl::memory 1048576 i (if (< (* 4 i) isa.vdl:+memory-bytes+) (mem-read 32 (+ +dram+ (* 4 i)) :le) 0)
                              :page 1024 :copies 512 :seen (p (vdl-line-seen-p p)))
             (isa.vdl::clut 32 i (vdl-clut-entry i) :page 32 :marks *vdl-clut-marks* :copies 241)))

(defun vdl-line (y kind addr)
  "line Y is of KIND, its bytes at ADDR: line 0 first, then in their order"
  (declare (type u32 y kind addr))
  (setq *line-kind* kind *line-addr* addr)
  (vdl-rows-line y)
  nil)

(defun vdl-reset-clut ()
  "load linear 5-bit-to-8-bit identity ramp into VDL CLUT"
  (dotimes (i 32)
    (let ((v (logior (ash i 3) (ash i -2))))
      (declare (type u8 v))
      (vdl-set-clut i v v v)))
  (setq *vdl-bg-rgb* 0)
  nil)

(defun vdl-power-on ()
  (vdl-reset-clut)
  (dotimes (i (* +screen-w+ +screen-h+))
    (setf (aref *vdl-rows-picture* i) 0))
  nil)

(defun vdl-rgb555 (p)
  "convert 16-bit RGB555 (0RRRRRGGGGGBBBBB) through the VDL CLUT to #x00RRGGBB, by src/isa/vdl"
  (declare (type u16 p))
  (let ((s (isa.vdl:make-screen)))
    (dotimes (i 32) (setf (aref (isa.vdl:screen-clut s) i) (vdl-clut-entry i)))
    (setf (isa.vdl:screen-data s) p)
    (isa.vdl:screen-step s (isa.vdl:screen-insn 1 isa.vdl:+linear+))
    (isa.vdl:screen-rgb s)))

(defun vdl-mem-read32 (addr)
  "DMA 32-bit little-endian read from DRAM or VRAM"
  (declare (type u32 addr))
  (let ((a (logand addr #xFFFFFFFC)))
    (declare (type u32 a))
    (cond
      ((< (+ a 3) +dram-size+) (mem-read 32 (+ +dram+ a) :le))
      ((and (>= a #x00200000) (< (+ a 3) #x00300000))
       (mem-read 32 (+ +vram+ (- a #x00200000)) :le))
      (t 0))))

(defun vdl-render-frame ()
  "scan out the 320x240 frame from VDL chain or direct VRAM framebuffer"
  (if (= (logand *clio-dispctl* 1) 0)
      (dotimes (y +screen-h+) (vdl-line y isa.vdl:+black+ 0))
      (let ((head (if (/= *clio-vdlptr* 0) *clio-vdlptr* *vdl-head*))
            (vdl-on (or (/= (logand *clio-dispctl* 2) 0)
                        (/= (logand *madam-mctl* #x20) 0))))
        (declare (type u32 head))
        (if (and vdl-on (/= head 0))
            ;; Walk VDL chain up to 240 lines (max 64 VDL nodes safety cap)
            (let ((ptr head) (y 0) (nodes 0))
              (declare (type u32 ptr y nodes))
              (loop while (and (/= ptr 0) (< y +screen-h+) (< nodes 64)) do
                (setq nodes (+ nodes 1))
                (let* ((dma (vdl-mem-read32 ptr))
                       (cur-fb (vdl-mem-read32 (+ ptr 4)))
                       (next-vdl (vdl-mem-read32 (+ ptr 12)))
                       (lines (logand dma #x1FF))
                       (extra (logand (ash dma -9) #x3F))
                       (use-fb (logand (ash dma -17) 1))
                       (lrform (logand (ash dma -23) 1)))
                  (declare (type u32 dma cur-fb next-vdl lines extra)
                           (type u8 use-fb lrform))
                  ;; Apply CLUT and display control command words
                  (dotimes (k extra)
                    (let ((cmd (vdl-mem-read32 (+ ptr 16 (* k 4)))))
                      (declare (type u32 cmd))
                      (cond
                        ((= (logand (ash cmd -31) 1) 0)
                         (let ((idx (logand (ash cmd -24) 31)))
                           (declare (type u8 idx))
                           (vdl-set-clut idx (logand (ash cmd -16) #xFF) (logand (ash cmd -8) #xFF) (logand cmd #xFF))))
                        ((= (logand (ash cmd -29) 7) 6)
                         (setq *vdl-bg-rgb* (logand cmd #xFFFFFF))))))
                  (when (= lines 0) (setq lines (- +screen-h+ y)))
                  (let ((row 0))
                    (declare (type u32 row))
                    (loop while (and (< row lines) (< y +screen-h+)) do
                      (if (= use-fb 1)
                          (if (= lrform 1)
                              (vdl-line y (+ isa.vdl:+top+ (logand row 1)) (+ cur-fb (* (ash row -1) 1280)))
                              (vdl-line y isa.vdl:+linear+ (+ cur-fb (* row 640))))
                          (vdl-line y isa.vdl:+fill+ 0))
                      (setq row (+ row 1) y (+ y 1))))
                  (setq ptr next-vdl)))
              (loop while (< y +screen-h+) do
                (vdl-line y isa.vdl:+fill+ 0)
                (setq y (+ y 1))))
            ;; Direct linear 320x240 RGB555 scan-out from HEAD (or VRAM $00200000)
            (let ((fb (if (/= head 0) head #x00200000)))
              (declare (type u32 fb))
              (dotimes (y +screen-h+)
                (vdl-line y isa.vdl:+linear+ (+ fb (* y 640))))))))
  nil)
