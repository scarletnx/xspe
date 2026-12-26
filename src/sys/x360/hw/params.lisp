;;;; params.lisp - Xbox 360 clocks, capacities, hardware thread counts and revision model queries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xenon tri-core 64-bit PowerPC at 3.2 GHz (2 SMT hardware threads per core = 6 threads,
;;;; PIR 0..5), 49.875 MHz timebase (ratio ~64), 512 MiB unified GDDR3 physical RAM at PA 0,
;;;; 10 MiB Xenos eDRAM backed in the wide space immediately above GDDR3 ([FREE60]).
;;;; Hardware revision queries fold to compile-time constants when one revision of family X360HW
;;;; is subscribed (the default: xenon), and emit a static CASE over *model-select* when
;;;; multiple revisions are subscribed via -DXSPE_X360HW_MODELS="xenon;jasper;corona".

(in-package :sys.x360.hw)

(defconstant +cpu-hz+       3200000000) ; 3.2 GHz Xenon core clock ([FREE60])
(defconstant +tb-hz+        49875000)   ; 49.875 MHz Xenon timebase ([FREE60])
(defconstant +tb-ratio+     64)         ; floor(3200000000 / 49875000) = 64
(defconstant +frame-ticks+  53333333)   ; 60 Hz display frame (~3.2 GHz / 60)
(defconstant +ms-ticks+     3200000)    ; 1 ms at 3.2 GHz
(defconstant +ram-size+     #x20000000) ; 512 MiB unified GDDR3 at PA 0x00000000
(defconstant +edram-pa+     #x20000000) ; wide-space backing for 10 MiB Xenos eDRAM
(defconstant +edram-size+   #x00A00000) ; 10 MiB eDRAM
(defconstant +threads+      6)          ; 3 cores x 2 SMT hardware threads (PIR 0..5)
(defconstant +cores+        3)
(defconstant +slice+        8000)       ; ticks per thread slice in deterministic round-robin

(declaim (type u64 *ticks* *insns* *pc-now*)
         (type u32 *exit-code*)
         (type u8 *hw-stop*))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *pc-now* 0)
(defparameter *hw-stop* 0)              ; 0: running, 1: fault/halt, 2: clean power-off
(defparameter *exit-code* 0)

;;; ---- Motherboard revision queries (zero-cost constant-folded for 1 revision) ----------------

(defun hw-rev-board-id ()        (the u8  (machine-model-value x360hw :board-id)))
(defun hw-rev-smc-major ()       (the u8  (machine-model-value x360hw :smc-major)))
(defun hw-rev-smc-minor ()       (the u8  (machine-model-value x360hw :smc-minor)))
(defun hw-rev-has-hdmi ()        (the u8  (machine-model-value x360hw :has-hdmi)))
(defun hw-rev-nand-mb ()         (the u32 (machine-model-value x360hw :nand-mb)))
(defun hw-rev-big-block ()       (the u8  (machine-model-value x360hw :big-block)))
(defun hw-rev-has-emmc ()        (the u8  (machine-model-value x360hw :has-emmc)))
(defun hw-rev-integrated-hana () (the u8  (machine-model-value x360hw :integrated-hana)))
(defun hw-rev-sb-rev ()          (the u8  (machine-model-value x360hw :sb-rev)))
(defun hw-rev-xenos-rev ()       (the u8  (machine-model-value x360hw :xenos-rev)))
(defun hw-rev-cb-ver ()          (the u32 (machine-model-value x360hw :cb-ver)))

(defun hw-rev-select (idx)
  "Select active Xbox 360 board revision index IDX when multiple X360HW revisions are subscribed."
  (declare (type u8 idx))
  (set-active-model-index x360hw idx))

;;; ---- Big-endian PowerPC bus <-> little/big-endian MMIO sub-word lane helpers --------------

(defun mmio-le32-merge (old-le off bytes v)
  "Merge a BYTES-wide (1, 2 or 4) big-endian bus write V at byte offset OFF into 32-bit LE register OLD-LE."
  (declare (type u32 old-le off bytes) (type u64 v))
  (case bytes
    (4 (bswap 32 (wrap 32 v)))
    (2 (let* ((sh (* 8 (logand off 2)))
              (lane (wrap 32 (bswap 16 (wrap 16 v)))))
         (declare (type u32 sh lane))
         (logior (logand old-le (lognot (ash #xFFFF sh))) (ash lane sh))))
    (t (let* ((sh (* 8 (logand off 3)))
              (lane (wrap 32 (wrap 8 v))))
         (declare (type u32 sh lane))
         (logior (logand old-le (lognot (ash #xFF sh))) (ash lane sh))))))

(defun mmio-le32-w1c (off bytes v)
  "Align a BYTES-wide (1, 2 or 4) big-endian bus write V at byte offset OFF into a 32-bit LE W1C/WO word."
  (declare (type u32 off bytes) (type u64 v))
  (case bytes
    (4 (bswap 32 (wrap 32 v)))
    (2 (ash (wrap 32 (bswap 16 (wrap 16 v))) (* 8 (logand off 2))))
    (t (ash (wrap 32 (wrap 8 v)) (* 8 (logand off 3))))))

(defun mmio-be32-merge (old-be off bytes v)
  "Merge a BYTES-wide (1, 2 or 4) big-endian bus write V at byte offset OFF into 32-bit BE register OLD-BE."
  (declare (type u32 old-be off bytes) (type u64 v))
  (case bytes
    (4 (wrap 32 v))
    (2 (let ((sh (* 8 (- 2 (logand off 2)))))
         (declare (type u32 sh))
         (logior (logand old-be (lognot (ash #xFFFF sh))) (ash (logand (wrap 32 v) #xFFFF) sh))))
    (t (let ((sh (* 8 (- 3 (logand off 3)))))
         (declare (type u32 sh))
         (logior (logand old-be (lognot (ash #xFF sh))) (ash (logand (wrap 32 v) #xFF) sh))))))

(defun mmio-be64-merge (old-be off bytes v)
  "Merge a BYTES-wide (1, 2, 4 or 8) big-endian bus write V at byte offset OFF into 64-bit BE register OLD-BE."
  (declare (type u64 old-be v) (type u32 off bytes))
  (case bytes
    (8 (wrap 64 v))
    (4 (let* ((sh (* 8 (- 4 (logand off 4))))
              (mask (wrap 64 (ash (wrap 64 #xFFFFFFFF) sh)))
              (lane (wrap 64 (ash (wrap 64 (wrap 32 v)) sh))))
         (declare (type u32 sh) (type u64 mask lane))
         (logior (logand old-be (lognot mask)) lane)))
    (2 (let* ((sh (* 8 (- 6 (logand off 6))))
              (mask (wrap 64 (ash (wrap 64 #xFFFF) sh)))
              (lane (wrap 64 (ash (wrap 64 (wrap 16 v)) sh))))
         (declare (type u32 sh) (type u64 mask lane))
         (logior (logand old-be (lognot mask)) lane)))
    (t (let* ((sh (* 8 (- 7 (logand off 7))))
              (mask (wrap 64 (ash (wrap 64 #xFF) sh)))
              (lane (wrap 64 (ash (wrap 64 (wrap 8 v)) sh))))
         (declare (type u32 sh) (type u64 mask lane))
         (logior (logand old-be (lognot mask)) lane)))))
