;;;; crc-modes.lisp - runtime CRC-32 (IEEE), CRC-32C (Castagnoli), and GHASH (NIST SP 800-38D).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Over guest memory, in the static Lisp subset (docs/lisp.md). Each is one text for every host (core/step.lisp) in the
;;;; steps of crcstep.lisp: carry-less products and a CRC of eight bytes where the build found an instruction for them,
;;;; tables where it did not: 8x256 words for a CRC (slicing by 8, core:crc32-slice8-table), Shoup's 4-bit method for
;;;; GHASH. The constants that a fold multiplies by are made of the polynomial when the kernel is read
;;;; (core:crc32-fold-const).

(in-package :lib)

(declaim (type (simple-array u32 (2048)) *crc32-s8* *crc32c-s8*)
         (type (simple-array (unsigned-byte 8) (240)) *ghash-hw-rk*)
         (type (simple-array (unsigned-byte 8) (16)) *ghash-state* *ghash-h* *ghash-blk*)
         (type (simple-array u64 (16)) *ghash-powers* *ghash-sw-hi* *ghash-sw-lo*)
         (type (simple-array u32 (16)) *ghash-red-tbl*)
         (type u32 *ghash-key-ready*)
         (type u64 *ghash-mul-hi* *ghash-mul-lo*))

(defvar *crc32-s8*       (crc32-slice8-table #xEDB88320))
(defvar *crc32c-s8*      (crc32-slice8-table #x82F63B78))

(defparameter *ghash-state*  (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ghash-h*      (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ghash-blk*    (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
;; H^8 .. H^1, each times x, its low word first: for GHASH-BLOCKS, and as bytes with a mask and the polynomial behind
;; them for AES-GCM's kernels (isa/*/aesgcm.lisp)
(defparameter *ghash-powers* (make-array 16 :element-type 'u64 :initial-element 0))
(defparameter *ghash-hw-rk*  (make-array 240 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ghash-sw-hi*  (make-array 16 :element-type 'u64 :initial-element 0))
(defparameter *ghash-sw-lo*  (make-array 16 :element-type 'u64 :initial-element 0))
(defparameter *ghash-key-ready* 0)
(defparameter *ghash-mul-hi* 0)
(defparameter *ghash-mul-lo* 0)

;; 4-bit GF(2^128) reduction table for Shoup's 4-bit method (x^128 + x^7 + x^2 + x + 1, #xE100..00).
(defvar *ghash-red-tbl*
  (let ((v (make-array 16 :element-type 'u32 :initial-element 0)))
    (dotimes (i 16 v)
      (let ((r 0))
        (dotimes (b 4)
          (when (logbitp b i)
            (setq r (logxor r (ash #xE100 (- (- 3 b)))))))
        (setf (aref v i) (logand r #xFFFF))))))

;;; ---- CRC-32 and CRC-32C ---------------------------------------------------------------------

;; the CRC of the eight bytes X after those of C: the instruction, or eight tables
(defmacro crc32-next8 (step table c x)
  `(if-step ,step
     (,step ,c ,x)
     (let ((x (logxor ,x ,c)))
       (declare (type u64 x))
       (logxor ,@(loop for i below 8 collect `(aref ,table (+ ,(* 256 (- 7 i)) (ldb (byte 8 ,(* 8 i)) x))))))))

;; the kernel NAME of (crc ea n): the CRC of the N bytes at EA after those of CRC, neither inverted. STEP is the
;; polynomial's step for eight bytes, TABLE its eight tables, POLY33 it itself with its highest bit, not reflected
(defmacro define-crc32 (name step table poly33)
  (flet ((k (bits) (list (crc32-fold-const (+ bits 32) poly33) (crc32-fold-const (- bits 32) poly33)))
         (fold (x k d) `(multiple-value-setq ,d (clmul-fold ,@x ,@k ,@d))))
    `(define-kernel ,name (crc ea n)
       (declare (type u32 crc ea n))
       (let ((c crc) (p ea) (rem n))
         (declare (type u32 c p rem))
         (if-step clmul-low
           ;; four streams of 128 bits, each folded over the other three, then one into the next
           (when (>= rem 64)
             (with-step-words (64 p x0 x1 x2 x3 x4 x5 x6 x7)
               (setq x0 (logxor x0 c) p (+ p 64) rem (- rem 64))
               (loop while (>= rem 64) do
                 (with-step-words (64 p d0 d1 d2 d3 d4 d5 d6 d7)
                   ,@(loop for x in '((x0 x1) (x2 x3) (x4 x5) (x6 x7)) for d in '((d0 d1) (d2 d3) (d4 d5) (d6 d7))
                           collect (fold x (k 512) d))
                   (setq x0 d0 x1 d1 x2 d2 x3 d3 x4 d4 x5 d5 x6 d6 x7 d7))
                 (setq p (+ p 64) rem (- rem 64)))
               ,@(loop for (x d) on '((x0 x1) (x2 x3) (x4 x5) (x6 x7)) when d collect (fold x (k 128) d))
               ;; what is left is a message of 16 bytes with the same CRC
               (setq c (crc32-next8 ,step ,table 0 x6))
               (setq c (crc32-next8 ,step ,table c x7))))
           nil)
         (loop while (>= rem 8) do
           (setq c (crc32-next8 ,step ,table c (mem-read 64 p :le)) p (+ p 8) rem (- rem 8)))
         (loop while (> rem 0) do
           (setq c (logxor (aref ,table (logand (logxor c (mem-read 8 p)) #xFF)) (ash c -8)) p (+ p 1) rem (- rem 1)))
         c))))

(define-crc32 crc32-bytes crc32-word8 *crc32-s8* #x104C11DB7)
(define-crc32 crc32c-bytes crc32c-word8 *crc32c-s8* #x11EDC6F41)

(defun crc32-update (crc ea n)
  "Incremental IEEE CRC-32 (#xEDB88320, pre/post inverted) of N bytes at guest EA starting from CRC."
  (declare (type u32 crc ea n))
  (logxor #xFFFFFFFF (crc32-bytes (logxor #xFFFFFFFF crc) ea n)))

(defun crc32 (ea n)
  "The CRC-32 of the N bytes at EA, as zip and gzip check their members: the reflected
   polynomial EDB88320h, kept and given back inverted [APPNOTE 4.4.7]."
  (declare (type u32 ea n))
  (crc32-update 0 ea n))

(defun crc32c-update (crc ea n)
  "Incremental Castagnoli CRC-32C (#x82F63B78, pre/post inverted) of N bytes at guest EA starting from CRC."
  (declare (type u32 crc ea n))
  (logxor #xFFFFFFFF (crc32c-bytes (logxor #xFFFFFFFF crc) ea n)))

(defun crc32c (ea n)
  "Castagnoli CRC-32C (#x82F63B78, pre/post inverted) of N bytes at guest EA."
  (declare (type u32 ea n))
  (crc32c-update 0 ea n))

;; for a caller that has a faster way than the tables where there is no instruction (core/gfx/common.lisp, by its name)
(defun crc32c-kernel (ea n)
  "the CRC-32C of the N bytes at guest EA and 1, or 0 and 0 where this build or this CPU has no instructions for it"
  (declare (type u32 ea n))
  (if (= (crc32c-bytes/way) 1) (values (crc32c ea n) 1) (values 0 0)))

;;; ---- GHASH over GF(2^128) (NIST SP 800-38D, x^128 + x^7 + x^2 + x + 1) ----------------------

(defun ghash-pack-be64 (arr off)
  (declare (type (simple-array (unsigned-byte 8) (16)) arr) (type u32 off))
  (logior (ash (the u64 (aref arr off)) 56)
          (ash (the u64 (aref arr (+ off 1))) 48)
          (ash (the u64 (aref arr (+ off 2))) 40)
          (ash (the u64 (aref arr (+ off 3))) 32)
          (ash (the u64 (aref arr (+ off 4))) 24)
          (ash (the u64 (aref arr (+ off 5))) 16)
          (ash (the u64 (aref arr (+ off 6))) 8)
          (the u64 (aref arr (+ off 7)))))

(defun ghash-unpack-be64 (arr off v)
  (declare (type (simple-array (unsigned-byte 8) (16)) arr) (type u32 off) (type u64 v))
  (setf (aref arr off)       (ldb (byte 8 56) v)
        (aref arr (+ off 1)) (ldb (byte 8 48) v)
        (aref arr (+ off 2)) (ldb (byte 8 40) v)
        (aref arr (+ off 3)) (ldb (byte 8 32) v)
        (aref arr (+ off 4)) (ldb (byte 8 24) v)
        (aref arr (+ off 5)) (ldb (byte 8 16) v)
        (aref arr (+ off 6)) (ldb (byte 8 8) v)
        (aref arr (+ off 7)) (ldb (byte 8 0) v))
  nil)

(defun ghash-put-rk-u64-le (off v)
  (declare (type u32 off) (type u64 v))
  (dotimes (i 8)
    (setf (aref *ghash-hw-rk* (+ off i)) (ldb (byte 8 (* 8 i)) v)))
  nil)

(defun ghash-gf128-mul-u64 (xhi xlo yhi ylo)
  "Exact NIST SP 800-38D GF(2^128) product of (XHI:XLO) and (YHI:YLO) -> *ghash-mul-hi*/*ghash-mul-lo*."
  (declare (type u64 xhi xlo yhi ylo))
  (let ((zhi 0) (zlo 0) (vhi yhi) (vlo ylo))
    (declare (type u64 zhi zlo vhi vlo))
    ;; Upper 64 bits of X (x^0 .. x^63)
    (dotimes (i 64)
      (when (= (logand (ash xhi (- (- 63 i))) 1) 1)
        (setq zhi (logxor zhi vhi) zlo (logxor zlo vlo)))
      (let ((lsb (logand vlo 1))
            (carry (logand vhi 1)))
        (declare (type u64 lsb carry))
        (setq vlo (logior (ash vlo -1) (ash carry 63))
              vhi (logxor (ash vhi -1) (if (= lsb 1) #xE100000000000000 0)))))
    ;; Lower 64 bits of X (x^64 .. x^127)
    (dotimes (i 64)
      (when (= (logand (ash xlo (- (- 63 i))) 1) 1)
        (setq zhi (logxor zhi vhi) zlo (logxor zlo vlo)))
      (let ((lsb (logand vlo 1))
            (carry (logand vhi 1)))
        (declare (type u64 lsb carry))
        (setq vlo (logior (ash vlo -1) (ash carry 63))
              vhi (logxor (ash vhi -1) (if (= lsb 1) #xE100000000000000 0)))))
    (setq *ghash-mul-hi* zhi *ghash-mul-lo* zlo))
  nil)

(defun ghash-store-rk-power (slot hi lo)
  "Store mul_x_ref(HI:LO) at slot SLOT (0..7) of *ghash-powers*, and in little-endian 128-bit format of *ghash-hw-rk*."
  (declare (type u32 slot) (type u64 hi lo))
  (let* ((carry (ash hi -63))
         (nhi (wrap 64 (logior (ash hi 1) (ash lo -63))))
         (nlo (wrap 64 (ash lo 1))))
    (declare (type u64 carry nhi nlo))
    (when (= carry 1)
      (setq nhi (logxor nhi #xC200000000000000)
            nlo (logxor nlo 1)))
    (setf (aref *ghash-powers* (* 2 slot)) nlo (aref *ghash-powers* (+ (* 2 slot) 1)) nhi)
    (ghash-put-rk-u64-le (* 16 slot) nlo)
    (ghash-put-rk-u64-le (+ (* 16 slot) 8) nhi))
  nil)

(defun ghash-build-tables ()
  "Populate 4-bit Shoup SW table (*ghash-sw-hi*/lo) and the powers of H (*ghash-powers*, *ghash-hw-rk*: H^8..H^1 + masks)."
  (let ((hhi (ghash-pack-be64 *ghash-h* 0))
        (hlo (ghash-pack-be64 *ghash-h* 8)))
    (declare (type u64 hhi hlo))
    ;; 4-bit Shoup table: entry [8] = H, [4] = H*x, [2] = H*x^2, [1] = H*x^3; remaining by XOR
    (setf (aref *ghash-sw-hi* 0) 0 (aref *ghash-sw-lo* 0) 0
          (aref *ghash-sw-hi* 8) hhi (aref *ghash-sw-lo* 8) hlo)
    (let ((i 4))
      (declare (type u32 i))
      (loop while (> i 0) do
        (let* ((phi (aref *ghash-sw-hi* (* 2 i)))
               (plo (aref *ghash-sw-lo* (* 2 i)))
               (lsb (logand plo 1))
               (carry (logand phi 1)))
          (declare (type u64 phi plo lsb carry))
          (setf (aref *ghash-sw-lo* i) (logior (ash plo -1) (ash carry 63))
                (aref *ghash-sw-hi* i) (logxor (ash phi -1) (if (= lsb 1) #xE100000000000000 0))))
        (setq i (ash i -1))))
    (let ((i 2))
      (declare (type u32 i))
      (loop while (< i 16) do
        (dotimes (j i)
          (setf (aref *ghash-sw-hi* (+ i j)) (logxor (aref *ghash-sw-hi* i) (aref *ghash-sw-hi* j))
                (aref *ghash-sw-lo* (+ i j)) (logxor (aref *ghash-sw-lo* i) (aref *ghash-sw-lo* j))))
        (setq i (* i 2))))
    ;; Hardware power table: slots 7..0 hold mul_x_ref(H^1) .. mul_x_ref(H^8)
    (let ((phi hhi) (plo hlo))
      (declare (type u64 phi plo))
      (dotimes (k 8)
        (ghash-store-rk-power (- 7 k) phi plo)
        (when (< k 7)
          (ghash-gf128-mul-u64 phi plo hhi hlo)
          (setq phi *ghash-mul-hi* plo *ghash-mul-lo*))))
    ;; bswap128 mask duplicated across 32 bytes at rk+128..159
    (dotimes (lane 2)
      (dotimes (b 16)
        (setf (aref *ghash-hw-rk* (+ 128 (* 16 lane) b)) (- 15 b))))
    ;; Gueron reduction polynomial #xC200000000000000 duplicated at rk+160..175
    (ghash-put-rk-u64-le 160 #xC200000000000000)
    (ghash-put-rk-u64-le 168 #xC200000000000000))
  (setq *ghash-key-ready* 1)
  nil)

(defun ghash-set-key (ea)
  "Load 16-byte GHASH subkey H from guest EA (cached when unchanged) and reset state to 0."
  (declare (type u32 ea))
  (let ((same *ghash-key-ready*))
    (declare (type u32 same))
    (dotimes (i 16)
      (let ((b (mem-read 8 (+ ea i))))
        (when (/= b (aref *ghash-h* i))
          (setq same 0)
          (setf (aref *ghash-h* i) b))))
    (when (= same 0) (ghash-build-tables)))
  (dotimes (i 16) (setf (aref *ghash-state* i) 0))
  nil)

(defun ghash-reset ()
  "Zero the 16-byte GHASH state while keeping the current key H."
  (dotimes (i 16) (setf (aref *ghash-state* i) 0))
  nil)

(defun ghash-mul-block-sw (xhi xlo)
  "Multiply 128-bit state (XHI:XLO) by H using 4-bit Shoup table -> *ghash-mul-hi*/*ghash-mul-lo*."
  (declare (type u64 xhi xlo))
  (let ((zhi 0) (zlo 0))
    (declare (type u64 zhi zlo))
    ;; Process nibbles from LSB (bit 0 of xlo) to MSB (bit 60 of xhi)
    (dotimes (nib 16)
      (let* ((idx (logand (ash xlo (- (* nib 4))) #xF))
             (rem (logand zlo #xF)))
        (declare (type u32 idx rem))
        (setq zlo (logior (ash zlo -4) (ash (logand zhi #xF) 60))
              zhi (logxor (ash zhi -4) (ash (the u64 (aref *ghash-red-tbl* rem)) 48)))
        (setq zhi (logxor zhi (aref *ghash-sw-hi* idx))
              zlo (logxor zlo (aref *ghash-sw-lo* idx)))))
    (dotimes (nib 16)
      (let* ((idx (logand (ash xhi (- (* nib 4))) #xF))
             (rem (logand zlo #xF)))
        (declare (type u32 idx rem))
        (setq zlo (logior (ash zlo -4) (ash (logand zhi #xF) 60))
              zhi (logxor (ash zhi -4) (ash (the u64 (aref *ghash-red-tbl* rem)) 48)))
        (setq zhi (logxor zhi (aref *ghash-sw-hi* idx))
              zlo (logxor zlo (aref *ghash-sw-lo* idx)))))
    (setq *ghash-mul-hi* zhi *ghash-mul-lo* zlo))
  nil)

(defun ghash-blocks-sw (ea nblocks)
  "Absorb NBLOCKS blocks at guest EA into *ghash-state*, 4 bits at a time by Shoup's table"
  (declare (type u32 ea nblocks))
  (let ((yhi (ghash-pack-be64 *ghash-state* 0)) (ylo (ghash-pack-be64 *ghash-state* 8)) (p ea))
    (declare (type u64 yhi ylo) (type u32 p))
    (dotimes (i nblocks)
      (ghash-mul-block-sw (logxor yhi (mem-read 64 p :be)) (logxor ylo (mem-read 64 (+ p 8) :be)))
      (setq yhi *ghash-mul-hi* ylo *ghash-mul-lo* p (+ p 16)))
    (ghash-unpack-be64 *ghash-state* 0 yhi)
    (ghash-unpack-be64 *ghash-state* 8 ylo))
  nil)

;; NBLOCKS blocks at guest EA into *ghash-state*: eight at once times H^8 .. H^1, or one times H, summed in three
;; products (low, middle, high) and reduced once by x^128 + x^127 + x^126 + x^121 + 1, the polynomial reflected
(define-kernel ghash-blocks (ea nblocks)
  (declare (type u32 ea nblocks))
  (if-step clmul-low
    (let ((y1 (ghash-pack-be64 *ghash-state* 0)) (y0 (ghash-pack-be64 *ghash-state* 8)) (p ea) (n nblocks)
          (l0 0) (l1 0) (m0 0) (m1 0) (h0 0) (h1 0))
      (declare (type u64 y1 y0 l0 l1 m0 m1 h0 h1) (type u32 p n))
      (macrolet ((into (a b step x0 x1 k0 k1)
                   `(multiple-value-bind (p0 p1) (,step ,x0 ,x1 ,k0 ,k1) (setq ,a (logxor ,a p0) ,b (logxor ,b p1))))
                 ;; the next block, with what came before it, times the power at SLOT
                 (block-times (slot)
                   `(with-step-words (64 p w0 w1)
                      (let ((x1 (logxor (bswap 64 w0) y1)) (x0 (logxor (bswap 64 w1) y0))
                            (k0 (aref *ghash-powers* ,(* 2 slot))) (k1 (aref *ghash-powers* ,(+ (* 2 slot) 1))))
                        (declare (type u64 x1 x0 k0 k1))
                        (setq y1 0 y0 0 p (+ p 16) n (- n 1))
                        (into l0 l1 clmul-low x0 x1 k0 k1) (into h0 h1 clmul-high x0 x1 k0 k1)
                        (into m0 m1 clmul-cross x0 x1 k0 k1) (into m0 m1 clmul-cross k0 k1 x0 x1))))
                 (reduce-half ()
                   `(multiple-value-bind (p0 p1) (clmul-low l0 l1 #xC200000000000000 0)
                      (let ((l l0)) (declare (type u64 l)) (setq l0 (logxor l1 p0) l1 (logxor l p1)))))
                 (reduce-sum ()
                   `(progn (setq l1 (logxor l1 m0) h0 (logxor h0 m1))
                           (reduce-half) (reduce-half)
                           (setq y0 (logxor l0 h0) y1 (logxor l1 h1) l0 0 l1 0 m0 0 m1 0 h0 0 h1 0))))
        (loop while (>= n 8) do
          (block-times 0) (block-times 1) (block-times 2) (block-times 3)
          (block-times 4) (block-times 5) (block-times 6) (block-times 7)
          (reduce-sum))
        (loop while (> n 0) do (block-times 7) (reduce-sum)))
      (ghash-unpack-be64 *ghash-state* 0 y1)
      (ghash-unpack-be64 *ghash-state* 8 y0))
    (ghash-blocks-sw ea nblocks))
  nil)

(defun ghash-tail (ea n)
  "Absorb the last N bytes (under 16) at guest EA, zeros behind them"
  (declare (type u32 ea n))
  (when (> n 0)
    (dotimes (i 16)
      (setf (aref *ghash-blk* i) (if (< i n) (mem-read 8 (+ ea i)) 0)))
    (ghash-mul-block-sw (logxor (ghash-pack-be64 *ghash-state* 0) (ghash-pack-be64 *ghash-blk* 0))
                        (logxor (ghash-pack-be64 *ghash-state* 8) (ghash-pack-be64 *ghash-blk* 8)))
    (ghash-unpack-be64 *ghash-state* 0 *ghash-mul-hi*)
    (ghash-unpack-be64 *ghash-state* 8 *ghash-mul-lo*))
  nil)

(defun ghash-update (ea n)
  "Update *ghash-state* with N bytes at guest EA, zeros behind a last block that is not whole."
  (declare (type u32 ea n))
  (ghash-blocks ea (ash n -4))
  (ghash-tail (+ ea (logand n #xFFFFFFF0)) (logand n 15)))

(defun ghash-update-sw (ea n)
  "GHASH-UPDATE by the table, for AES-GCM without instructions."
  (declare (type u32 ea n))
  (ghash-blocks-sw ea (ash n -4))
  (ghash-tail (+ ea (logand n #xFFFFFFF0)) (logand n 15)))

(defun ghash-finish (out-ea)
  "Write the 16-byte GHASH digest to guest memory at OUT-EA."
  (declare (type u32 out-ea))
  (dotimes (i 16) (mem-write 8 (+ out-ea i) (aref *ghash-state* i)))
  nil)

(defun ghash (key-ea ea n out-ea)
  "One-shot GHASH of N bytes at EA under 16-byte key H at KEY-EA -> 16-byte digest at OUT-EA."
  (declare (type u32 key-ea ea n out-ea))
  (ghash-set-key key-ea)
  (ghash-update ea n)
  (ghash-finish out-ea)
  nil)

(defun ghash-sw (key-ea ea n out-ea)
  "One-shot software GHASH of N bytes at EA under 16-byte key H at KEY-EA -> 16-byte digest at OUT-EA."
  (declare (type u32 key-ea ea n out-ea))
  (ghash-set-key key-ea)
  (ghash-update-sw ea n)
  (ghash-finish out-ea)
  nil)
