;;;; state.lisp - Tilera TILE-Gx (64-bit) and TILEPro (32-bit) architected state and helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TILEISA] Tilera TILE-Gx / TILEPro Instruction Set Architecture:
;;;;   - 64 general-purpose registers r0..r63 (r55 = lr, r63 = zero hardwired 0)
;;;;   - Parallel 64-bit little-endian VLIW bundles:
;;;;       X-mode: 2 parallel slots (X0, X1)
;;;;       Y-mode: 3 parallel slots (Y0, Y1, Y2)
;;;;     All slots in a bundle read pre-bundle register values (tile-r) and commit
;;;;     results (tile-rnext) simultaneously at bundle end.
;;;;   - Special Purpose Registers (SPRs): CMPEXCH_VALUE (#x2780), EX_CONTEXT_0_0/1,
;;;;     CYCLE, SYSTEM_SAVE_0_0..3.

(in-package :isa.tile)

(defisa tile-x0 :width 32 :endian :little :state tile :doc "Tilera VLIW X0 pipe")
(defisa tile-x1 :width 32 :endian :little :state tile :doc "Tilera VLIW X1 pipe")
(defisa tile-y0 :width 32 :endian :little :state tile :doc "Tilera VLIW Y0 pipe")
(defisa tile-y1 :width 32 :endian :little :state tile :doc "Tilera VLIW Y1 pipe")
(defisa tile-y2 :width 16 :endian :little :state tile :doc "Tilera VLIW Y2 memory pipe")

(defstruct (tile (:conc-name tile-))
  (r (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (rnext (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (spr (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (cmpexch-val 0 :type (unsigned-byte 64)) ; SPR CMPEXCH_VALUE (#x2780)
  (ex0 0 :type (unsigned-byte 64))         ; SPR EX_CONTEXT_0_0 (IRET PC)
  (ex1 0 :type (unsigned-byte 64))         ; SPR EX_CONTEXT_0_1 (IRET ICS/PL)
  (cycles 0 :type (unsigned-byte 64))      ; SPR CYCLE
  (pc 0 :type (unsigned-byte 64))
  (npc 0 :type (unsigned-byte 64))
  (exc 0 :type (unsigned-byte 8))
  (exc-arg 0 :type (unsigned-byte 8)))

(defconstant +treg-lr+ 55)
(defconstant +treg-zero+ 63)

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-swint+ 2)
(defconstant +exc-nap+ 3)

(defexceptions tile :place (tile-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:swint +exc-swint+) (:nap +exc-nap+)))

(defregs tile
  (gpr :count 64 :width 64 :role :gpr :slot tile-r :zero 63)
  (cmpexch :width 64 :slot tile-cmpexch-val)
  (ex0 :width 64 :slot tile-ex0)
  (ex1 :width 64 :slot tile-ex1))

(defcontrol tile :pc (tile-pc cpu) :npc (tile-npc cpu)
  :addr-width 32 :storage 64 :insn-bytes 8 :rel-base :pc)

(defmem tile :order :le :addr-width 32)

;;; ---- register & SPR accessors ---------------------------------------------

(defun tile-r-read (cpu idx)
  "Read pre-bundle register R[IDX] (r63 = 0)."
  (declare (type tile cpu) (type (unsigned-byte 8) idx))
  (let ((k (logand idx 63)))
    (if (= k 63) 0 (aref (tile-r cpu) k))))

(defun tile-r-write (cpu idx val)
  "Stage write to RNEXT[IDX] (committed at bundle end; r63 ignored)."
  (declare (type tile cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 64) val))
  (let ((k (logand idx 63)))
    (when (/= k 63)
      (setf (aref (tile-rnext cpu) k) (wrap 64 val))))
  nil)

(defun tile-r-read32 (cpu idx)
  (declare (type tile cpu) (type (unsigned-byte 8) idx))
  (logand (tile-r-read cpu idx) #xFFFFFFFF))

(defun tile-r-write32 (cpu idx val)
  (declare (type tile cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 32) val))
  (tile-r-write cpu idx (logand val #xFFFFFFFF)))

(defun tile-spr-read (cpu spr)
  (declare (type tile cpu) (type (unsigned-byte 16) spr))
  (case spr
    (#x2780 (tile-cmpexch-val cpu))
    (#x2405 (tile-ex0 cpu))
    (#x2406 (tile-ex1 cpu))
    (#x2781 (tile-cycles cpu))
    (t (aref (tile-spr cpu) (logand spr 63)))))

(defun tile-spr-write (cpu spr val)
  (declare (type tile cpu) (type (unsigned-byte 16) spr) (type (unsigned-byte 64) val))
  (case spr
    (#x2780 (setf (tile-cmpexch-val cpu) val))
    (#x2405 (setf (tile-ex0 cpu) val))
    (#x2406 (setf (tile-ex1 cpu) val))
    (#x2781 (setf (tile-cycles cpu) val))
    (t (setf (aref (tile-spr cpu) (logand spr 63)) val)))
  nil)

;;; ---- integer, saturation, bit manipulation and CRC32 helpers --------------

(defun tile-sext64 (val bits)
  "Sign-extend BITS-bit unsigned value VAL (1..63) to signed 64-bit."
  (declare (type (unsigned-byte 64) val) (type (unsigned-byte 8) bits))
  (let* ((mask (- (ash 1 bits) 1))
         (sign (ash 1 (- bits 1)))
         (v (logand val mask)))
    (if (/= (logand v sign) 0) (- v (ash 1 bits)) v)))

(defun tile-s64 (u)
  "Interpret unsigned 64-bit U as signed 64-bit."
  (declare (type (unsigned-byte 64) u))
  (if (/= (logand u #x8000000000000000) 0)
      (- (the (signed-byte 64) (logand u #x7FFFFFFFFFFFFFFF)) #x7FFFFFFFFFFFFFFF 1)
      u))

(defun tile-s32 (u)
  (declare (type (unsigned-byte 64) u))
  (tile-sext64 (logand u #xFFFFFFFF) 32))

(defun tile-s16 (u)
  (declare (type (unsigned-byte 64) u))
  (tile-sext64 (logand u #xFFFF) 16))

(defun tile-s8 (u)
  (declare (type (unsigned-byte 64) u))
  (tile-sext64 (logand u #xFF) 8))

(defun tile-sat32 (s)
  (declare (type (signed-byte 64) s))
  (cond ((> s #x7FFFFFFF) #x7FFFFFFF) ((< s (- #x80000000)) (- #x80000000)) (t s)))

(defun tile-sat16 (s)
  (declare (type (signed-byte 64) s))
  (cond ((> s 32767) 32767) ((< s -32768) -32768) (t s)))

(defun tile-sat8u (s)
  (declare (type (signed-byte 64) s))
  (cond ((> s 255) 255) ((< s 0) 0) (t s)))

(defun tile-clz64 (x)
  (declare (type (unsigned-byte 64) x))
  (dotimes (k 64 64)
    (when (/= (logand (ash x (- (- 63 k))) 1) 0) (return k))))

(defun tile-ctz64 (x)
  (declare (type (unsigned-byte 64) x))
  (dotimes (k 64 64)
    (when (/= (logand (ash x (- k)) 1) 0) (return k))))

(defun tile-popcnt64 (x)
  (declare (type (unsigned-byte 64) x))
  (let ((n 0))
    (declare (type (unsigned-byte 8) n))
    (dotimes (k 64 n)
      (when (/= (logand (ash x (- k)) 1) 0) (setq n (+ n 1))))))

(defun tile-revbits64 (x)
  (declare (type (unsigned-byte 64) x))
  (let ((r 0))
    (declare (type (unsigned-byte 64) r))
    (dotimes (k 64 r)
      (when (/= (logand (ash x (- k)) 1) 0)
        (setq r (logior r (ash 1 (- 63 k))))))))

(defun tile-revbytes64 (x)
  (declare (type (unsigned-byte 64) x))
  (let ((r 0))
    (declare (type (unsigned-byte 64) r))
    (dotimes (k 8 r)
      (setq r (logior r (ash (logand (ash x (* -8 k)) #xFF) (* 8 (- 7 k))))))))

(defun tile-bitmask64 (start end)
  "Circular bitmask from bit START up to bit END inclusive (mod 64)."
  (declare (type (unsigned-byte 8) start end))
  (let ((s (logand start 63)) (e (logand end 63)) (m 0))
    (declare (type (unsigned-byte 8) s e) (type (unsigned-byte 64) m))
    (let ((k s))
      (loop
        (setq m (logior m (ash 1 k)))
        (when (= k e) (return m))
        (setq k (logand (+ k 1) 63))))))

(defun tile-crc32-byte (crc b)
  "One byte of IEEE 802.3 CRC-32 (reflected polynomial #xEDB88320)."
  (declare (type (unsigned-byte 32) crc) (type (unsigned-byte 8) b))
  (let ((c (logxor crc b)))
    (declare (type (unsigned-byte 32) c))
    (dotimes (k 8 c)
      (setq c (if (/= (logand c 1) 0)
                  (logxor (ash c -1) #xEDB88320)
                  (ash c -1))))))
