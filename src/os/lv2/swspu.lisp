;;;; swspu.lisp - Cell SPU grv compute offload bridge for swgrvraster.lisp on PS3 GameOS (LV2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after swgrvraster.lisp, os/lv2/cellplan.lisp, gen/grvspupl.lisp, and src/rec/grvspurt.lisp
;;;; on XSPE_PLATFORM=lv2 with XSPE_GPU=sw. Overrides SWG-SPU-* hooks in swgrvraster.lisp:
;;;;   - Opens up to OS.LV2.CELLPLAN:+CELL-SPU-CORES+ (6) persistent SPU threads running the
;;;;     derived resident DMA stub (REC::*GSPU-RT-CODE*).
;;;;   - Compiles each snapshotted core:grv pipeline once via REC:GRVSPURT-COMPILE and caches its
;;;;     SPU machine code in LV2's dynamic 1 MiB kernel arena (zero static ELF .bss bloat).
;;;;   - Queries OS.LV2.CELLPLAN:CELL-RT-PICK-DOMAIN for each dispatch so Cell's declarative cost
;;;;     model routes big pixel dispatches onto SPUs and keeps tiny dispatches on PPU; unsupported
;;;;     pipelines (floats, u64, atomics) or unavailable SPUs fall back transparently to GRVRUN-WAVE.

(in-package :present)

(defhost host-spu-grv-open ((rt-code (simple-array u32 (#.rec::+gspu-rt-words+)))
                            (rt-words u32) (rt-at u32) (max-spus u32)) s32
  "open LV2 multi-SPU compute group (1..MAX-SPUS) running RT-CODE at RT-AT -> active SPU count, or 0"
  (declare (ignore rt-code rt-words rt-at max-spus))
  0)

(defhost host-spu-grv-close () nil
  "shut down the LV2 multi-SPU compute group cleanly"
  nil)

(defhost host-spu-grv-store-pipe ((handle u32) (code (simple-array u32 (16384))) (words u32)) u32
  "copy WORDS compiled SPU instructions for pipeline HANDLE into LV2 dynamic SPU kernel arena -> 1 or 0"
  (declare (ignore handle code words))
  0)

(defhost host-spu-grv-dispatch ((b0 (simple-array u32 (#.+swg-mem-words+)))
                                (b2 (simple-array u32 (#.+swg-out-words+)))
                                (b3 (simple-array u32 (#.+swg-up-words+)))
                                (meta (simple-array u32 (24)))) u32
  "dispatch compiled SPU pipeline across active LV2 SPU threads -> 1 if executed, 0 to fall back to PPU"
  (declare (ignore b0 b2 b3 meta))
  0)

(declaim (type (simple-array u8 (513)) *swg-spu-pipe-ok* *swg-spu-pipe-multi*)
         (type (simple-array u32 (24)) *swg-spu-meta*)
         (type u32 *swg-spu-n* *swg-spu-pipes-ok* *swg-spu-pipes-refused*)
         (type u64 *swg-spu-dispatches*))
(defvar *swg-spu-pipe-ok* (make-array 513 :element-type 'u8 :initial-element 0))
(defvar *swg-spu-pipe-multi* (make-array 513 :element-type 'u8 :initial-element 0))
(defvar *swg-spu-meta* (make-array 24 :element-type 'u32 :initial-element 0))
(defparameter *swg-spu-n* 0)
(defparameter *swg-spu-pipes-ok* 0)
(defparameter *swg-spu-pipes-refused* 0)
(defparameter *swg-spu-dispatches* 0)

(defun swg-spu-open ()
  "initialize Cell pass-planner and open LV2 multi-SPU compute group"
  (os.lv2.cellplan:cell-rt-ensure-init)
  (dotimes (i 513)
    (setf (aref *swg-spu-pipe-ok* i) 0
          (aref *swg-spu-pipe-multi* i) 0))
  (setq *swg-spu-pipes-ok* 0 *swg-spu-pipes-refused* 0 *swg-spu-dispatches* 0)
  (let ((n (host-spu-grv-open rec::*gspu-rt-code* rec::+gspu-rt-words+
                              rec::+gspu-rt-at+ os.lv2.cellplan:+cell-spu-cores+)))
    (declare (type s32 n))
    (setq *swg-spu-n* (if (> n 0) (wrap 32 n) 0))
    (os.lv2.cellplan:cell-rt-set-spu-avail (if (> *swg-spu-n* 0) 1 0))
    *swg-spu-n*))

(defun swg-spu-close ()
  "close LV2 multi-SPU compute group cleanly"
  (when (> *swg-spu-n* 0)
    (host-spu-grv-close)
    (setq *swg-spu-n* 0))
  nil)

(defun swg-spu-compile-pipe (handle)
  "compile the active optimized core:grv graph for pipeline HANDLE onto Cell SPU -> 1 ok, 0 PPU fallback"
  (declare (type u32 handle))
  (when (or (= *swg-spu-n* 0) (= handle 0) (> handle 512))
    (return-from swg-spu-compile-pipe 0))
  (let ((nw (rec:grvspurt-compile)))
    (declare (type u32 nw))
    (if (and (> nw 0) (= (host-spu-grv-store-pipe handle rec:*gspu-code* nw) 1))
        (progn
          (setf (aref *swg-spu-pipe-ok* handle) 1
                (aref *swg-spu-pipe-multi* handle) (wrap 8 rec:*gspu-multi-spu*))
          (setq *swg-spu-pipes-ok* (+ *swg-spu-pipes-ok* 1))
          1)
        (progn
          (setf (aref *swg-spu-pipe-ok* handle) 0)
          (setq *swg-spu-pipes-refused* (+ *swg-spu-pipes-refused* 1))
          0))))

(defun swg-spu-dispatch (handle at w h gx-n)
  "dispatch pipeline HANDLE on LV2 Cell SPUs when compiled and chosen by :cell pass-planner -> 1 ran, 0 PPU fallback"
  (declare (type u32 handle at w h gx-n))
  (when (or (= *swg-spu-n* 0) (= handle 0) (> handle 512) (= (aref *swg-spu-pipe-ok* handle) 0))
    (return-from swg-spu-dispatch 0))
  (let* ((items (wrap 64 (* w h)))
         (xbytes (min (wrap 64 (* w h 4)) (wrap 64 os.lv2.cellplan:+cell-spu-usable-ls-bytes+)))
         (dom (os.lv2.cellplan:cell-rt-pick-domain
               os.lv2.cellplan:*cell-rt-table*
               os.lv2.cellplan:+cell-op-dispatch+
               items xbytes
               os.lv2.cellplan:+cell-mem-xdr+
               os.lv2.cellplan:+cell-mem-xdr+)))
    (declare (type u64 items xbytes) (type u32 dom))
    (when (/= dom os.lv2.cellplan:+cell-dom-spu+)
      (return-from swg-spu-dispatch 0))
    (let* ((w0 (ash at -2))
           (lim (ash *swg-up-total* -2))
           (pic-off (gputrack:gputrack-slot-pic-off gputrack:*gputrack* *swg-slot*))
           (strips (if (>= isel::*grv-group-log2* 2) (ash 1 (- isel::*grv-group-log2* 2)) 1)))
      (declare (type u32 w0 lim pic-off strips))
      (setf (aref *swg-spu-meta* 0) handle
            (aref *swg-spu-meta* 1) (aref *swg-spu-pipe-multi* handle)
            (aref *swg-spu-meta* 2) w
            (aref *swg-spu-meta* 3) h
            (aref *swg-spu-meta* 4) gx-n
            (aref *swg-spu-meta* 5) strips
            (aref *swg-spu-meta* 6) (* +swg-mem-words+ 4)
            (aref *swg-spu-meta* 7) pic-off
            (aref *swg-spu-meta* 8) *swg-pic-slot-bytes*
            (aref *swg-spu-meta* 9) *swg-up-total*
            (aref *swg-spu-meta* 10) at)
      (dotimes (k 7)
        (setf (aref *swg-spu-meta* (+ 11 k))
              (if (< (+ w0 k) lim) (aref *swg-up* (+ w0 k)) 0)))
      (if (= (host-spu-grv-dispatch *swg-mem* *swg-out* *swg-up* *swg-spu-meta*) 1)
          (progn
            (setq *swg-spu-dispatches* (+ *swg-spu-dispatches* 1))
            1)
          0))))

(defun swg-spu-status ()
  "print Cell SPU compute offload counts"
  (host-write-string ", spu ") (host-write-udec *swg-spu-dispatches*)
  (host-write-string " dispatches (") (host-write-udec *swg-spu-n*)
  (host-write-string " SPUs, ") (host-write-udec *swg-spu-pipes-ok*)
  (host-write-string " ok, ") (host-write-udec *swg-spu-pipes-refused*)
  (host-write-string " ppu-fallback)")
  nil)
