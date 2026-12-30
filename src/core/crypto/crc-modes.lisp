;;;; crc-modes.lisp - runtime CRCs (width 8/16/32, reflected and non-reflected, guest memory and arrays) and GHASH.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Over guest memory and arrays, in the static Lisp subset (docs/lisp.md). 32-bit reflected kernels use the steps of
;;;; crcstep.lisp (carry-less products and an eight-byte CRC instruction where the host has them, 8x256 slicing-by-8
;;;; tables where it does not, core:crc32-slice8-table); width 8, 16, and non-reflected CRCs use 256-entry byte tables;
;;;; GHASH uses Shoup's 4-bit method. The constants that a fold multiplies by are made of the polynomial when the
;;;; kernel is read (core:crc32-fold-const).

(in-package :lib)

(declaim (type (simple-array (unsigned-byte 8) (240)) *ghash-hw-rk*)
         (type (simple-array (unsigned-byte 8) (16)) *ghash-state* *ghash-h* *ghash-blk*)
         (type (simple-array u64 (128)) *ghash-powers*) (type u32 *ghash-far*)
         (type (simple-array u64 (16)) *ghash-sw-hi* *ghash-sw-lo*)
         (type (simple-array u32 (16)) *ghash-red-tbl*)
         (type u32 *ghash-key-ready*)
         (type u64 *ghash-mul-hi* *ghash-mul-lo*))

(defparameter *ghash-state*  (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ghash-h*      (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ghash-blk*    (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
;; H^32 .. H^1, each times x, its low word first, and behind them both words' sum of each, twice, for GHASH-BLOCKS: up to
;; H^*GHASH-FAR*, eight with the key and more when a message is long enough. And H^8 .. H^1 as bytes, with a mask and the
;; polynomial behind them, for AES-GCM's kernels (isa/*/aesgcm.lisp)
(defparameter *ghash-far* 0)
(defparameter *ghash-powers* (make-array 128 :element-type 'u64 :initial-element 0))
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

;;; ---- CRCs (width 8/16/32, :lsb/:msb order, guest memory & arrays) --------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun crc-table (width poly order)
    "Build a 256-entry byte lookup table for WIDTH (8/16/32), normal generator POLY, and ORDER (:lsb or :msb)."
    (let* ((elem (case width (8 'u8) (16 'u16) (t 'u32)))
           (mask (- (ash 1 width) 1))
           (p (logand poly mask))
           (tbl (make-array 256 :element-type elem :initial-element 0)))
      (if (eq order :lsb)
          (let ((pref (crc32-bitrev p width)))
            (dotimes (i 256 tbl)
              (let ((c i))
                (dotimes (b 8)
                  (declare (ignore b))
                  (setq c (if (logbitp 0 c) (logxor (ash c -1) pref) (ash c -1))))
                (setf (aref tbl i) (logand c mask)))))
          (let ((top (ash 1 (- width 1)))
                (sh (- width 8)))
            (dotimes (i 256 tbl)
              (let ((c (ash i sh)))
                (dotimes (b 8)
                  (declare (ignore b))
                  (setq c (logand (if (/= (logand c top) 0) (logxor (ash c 1) p) (ash c 1)) mask)))
                (setf (aref tbl i) c))))))))

;; the CRC of the eight bytes X after those of C: the instruction, or eight tables
(defmacro crc32-next8 (step table c x)
  `(if-step ,step
     (,step ,c ,x)
     (let ((x (logxor ,x ,c)))
       (declare (type u64 x))
       (logxor ,@(loop for i below 8 collect `(aref ,table (+ ,(* 256 (- 7 i)) (ldb (byte 8 ,(* 8 i)) x))))))))

;; The CRC by folds: N streams of 128 bits, each folded over the others, N what the host has under way at once; then as few as
;; the rest of the message has room for, at last one. A stream is two words, the streams stand in the order of the message
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun step-names (name n) (loop for i below n collect (intern (format nil "~A~D" name i) :lib)))
  (defun crc32-folds (n poly33)
    "the text that takes 16 bytes or more of the REM at P into X0 and X1, a message with the same CRC, C the CRC before; HAVE
     is 1 then"
    (let ((xs (step-names "X" (* 2 n))) (ds (step-names "D" (* 2 n))))
      (labels ((words (l m) (subseq l 0 (* 2 m)))
               (fold (x m d)
                 "the first M streams of X into D, which stands M streams further on"
                 `(multiple-value-setq ,(words xs m)
                    (clmul-fold ,@(words x m)
                                ,@(loop repeat m collect (crc32-fold-const (+ (* 128 m) 32) poly33) collect (crc32-fold-const (- (* 128 m) 32) poly33))
                                ,@d)))
               (next (m) `(setq p (+ p ,(* 16 m)) rem (- rem ,(* 16 m)))))
        `(progn
           ,@(loop for (m less) on (remove-duplicates (list n (min n 4) 1))
                   collect `(when (and (= have 0) (>= rem ,(* 16 m)))
                              (with-step-words (64 p ,@(words ds m))
                                (multiple-value-setq ,(words xs m) (words-xor ,@(words ds m) c ,@(loop repeat (- (* 2 m) 1) collect 0))))
                              ,(next m)
                              (setq have 1))
                   collect `(when (= have 1)
                              (loop while (>= rem ,(* 16 m)) do
                                (with-step-words (64 p ,@(words ds m)) ,(fold xs m (words ds m)))
                                ,(next m))
                              ,@(when less
                                  (loop for h = (floor m 2) then (floor h 2) while (>= h less)
                                        collect (fold xs h (words (nthcdr (* 2 h) xs) h)))))))))))

;; Define CRC NAME of WIDTH (8/16/32), normal generator POLY, ORDER (:lsb reflected or :msb non-reflected),
;; initial value START, and final XOR END. Optional :STEP names a 64-bit host step for 32-bit reflected kernels.
(defmacro define-crc (name width poly order start end &key step)
  (ecase width ((8 16 32) nil))
  (ecase order ((:lsb :msb) nil))
  (let* ((pkg (find-package :lib))
         (sname (symbol-name name))
         (tab-sym (intern (format nil "*~A-TAB*" sname) pkg))
         (byte-fn (intern (format nil "~A-BYTE" sname) pkg))
         (bytes-fn (intern (format nil "~A-BYTES" sname) pkg))
         (update-fn (intern (format nil "~A-UPDATE" sname) pkg))
         (bytes-arr-mac (intern (format nil "~A-BYTES-ARRAY" sname) pkg))
         (update-arr-mac (intern (format nil "~A-UPDATE-ARRAY" sname) pkg))
         (arr-mac (intern (format nil "~A-ARRAY" sname) pkg))
         (mask (- (ash 1 width) 1))
         (p0 (logand poly mask))
         (s0 (logand start mask))
         (e0 (logand end mask))
         (slice8-p (and (= width 32) (eq order :lsb) step))
         (elem-type (case width (8 'u8) (16 'u16) (t 'u32)))
         (tab-len (if slice8-p 2048 256))
         (poly33 (logior (ash 1 32) p0))
         (poly-ref (crc32-bitrev p0 width))
         (update-arr-body
           (if (= e0 0)
               `(list ',bytes-arr-mac crc arr off len)
               `(list 'logxor ,e0
                      (list ',bytes-arr-mac (list 'logxor ,e0 (list 'logand crc ,mask)) arr off len))))
         (arr-body
           (if (= e0 0)
               `(list ',bytes-arr-mac ,s0 arr off len)
               `(list 'logxor ,e0 (list ',bytes-arr-mac ,s0 arr off len)))))
    `(progn
       (declaim (type (simple-array ,elem-type (,tab-len)) ,tab-sym))
       (defvar ,tab-sym ,(if slice8-p
                             `(crc32-slice8-table ,poly-ref)
                             `(crc-table ,width ,p0 ,order)))
       (defun ,byte-fn (crc b)
         (declare (type u32 crc b))
         ,(cond
            ((= width 8)
             `(aref ,tab-sym (logand (logxor crc b) #xFF)))
            ((eq order :lsb)
             `(logxor (aref ,tab-sym (logand (logxor crc b) #xFF))
                      ,(if (= width 16) `(logand (ash crc -8) #xFF) `(ash crc -8))))
            ((= width 16)
             `(logand (logxor (ash crc 8)
                              (aref ,tab-sym (logand (logxor (ash crc -8) b) #xFF)))
                      #xFFFF))
            (t
             `(logxor (wrap 32 (ash crc 8))
                      (aref ,tab-sym (logand (logxor (ash crc -24) b) #xFF))))))
       ,(if slice8-p
            `(define-kernel ,bytes-fn (crc ea n)
               (declare (type u32 crc ea n))
               (let ((c crc) (p ea) (rem n))
                 (declare (type u32 c p rem))
                 (if-step clmul-low
                   (with-step-side (n clmul-fold)
                     `(let ((have 0) ,@(mapcar (lambda (x) (list x 0)) (step-names "X" (* 2 n))))
                        (declare (type u32 have) (type u64 ,@(step-names "X" (* 2 n))))
                        ,(crc32-folds n ,poly33)
                        (when (= have 1)
                          (setq c (crc32-next8 ,',step ,',tab-sym 0 x0))
                          (setq c (crc32-next8 ,',step ,',tab-sym c x1)))))
                   nil)
                 (loop while (>= rem 8) do
                   (setq c (crc32-next8 ,step ,tab-sym c (mem-read 64 p :le)) p (+ p 8) rem (- rem 8)))
                 (loop while (> rem 0) do
                   (setq c (logxor (aref ,tab-sym (logand (logxor c (mem-read 8 p)) #xFF)) (ash c -8)) p (+ p 1) rem (- rem 1)))
                 c))
            `(defun ,bytes-fn (crc ea n)
               (declare (type u32 crc ea n))
               (let ((c (logand crc ,mask)) (p ea) (rem n))
                 (declare (type u32 c p rem))
                 (loop while (> rem 0) do
                   (setq c (,byte-fn c (mem-read 8 p))
                         p (wrap 32 (+ p 1))
                         rem (- rem 1)))
                 c)))
       (defun ,update-fn (crc ea n)
         (declare (type u32 crc ea n))
         ,(if (= e0 0)
              `(,bytes-fn (logand crc ,mask) ea n)
              `(logxor ,e0 (,bytes-fn (logxor ,e0 (logand crc ,mask)) ea n))))
       (defun ,name (ea n)
         (declare (type u32 ea n))
         ,(if (= e0 0)
              `(,bytes-fn ,s0 ea n)
              `(logxor ,e0 (,bytes-fn ,s0 ea n))))
       (defmacro ,bytes-arr-mac (crc arr off len)
         (let ((c (gensym "C")) (base (gensym "BASE")) (cnt (gensym "CNT")) (i (gensym "I")))
           (list 'let (list (list c (list 'logand crc ,mask)) (list base off) (list cnt len) (list i 0))
                 (list 'declare (list 'type 'u32 c base cnt i))
                 (list 'loop 'while (list '< i cnt) 'do
                       (list 'setq c (list ',byte-fn c (list 'aref arr (list '+ base i)))
                             i (list '+ i 1)))
                 c)))
       (defmacro ,update-arr-mac (crc arr off len) ,update-arr-body)
       (defmacro ,arr-mac (arr off len) ,arr-body))))

(define-crc crc32        32 #x04C11DB7 :lsb #xFFFFFFFF #xFFFFFFFF :step crc32-word8)
(define-crc crc32c       32 #x1EDC6F41 :lsb #xFFFFFFFF #xFFFFFFFF :step crc32c-word8)
(define-crc crc32-ogg    32 #x04C11DB7 :msb 0          0)
(define-crc crc16-ccitt  16 #x1021     :msb #xFFFF     0)
(define-crc crc16-xmodem 16 #x1021     :msb 0          0)
(define-crc crc16-x25    16 #x1021     :lsb #xFFFF     #xFFFF)
(define-crc crc16-ibm    16 #x8005     :lsb 0          0)
(define-crc crc16-umts   16 #x8005     :msb 0          0)
(define-crc crc8-smbus    8 #x07       :msb 0          0)
(define-crc crc8-jc       8 #x8D       :msb 0          0)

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
    (let ((i (+ 48 (* 2 slot))))
      (declare (type u32 i))
      (setf (aref *ghash-powers* i) nlo (aref *ghash-powers* (+ i 1)) nhi
            (aref *ghash-powers* (+ i 64)) (logxor nlo nhi) (aref *ghash-powers* (+ i 65)) (logxor nlo nhi)))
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
  (setq *ghash-key-ready* 1 *ghash-far* 8)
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

;; The steps of GHASH for M blocks side by side, each a list of 2 M words
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ghash-swapped (v) "the words V, each pair the other way round" (loop for (a b) on v by #'cddr collect b collect a))
  (defun ghash-power (e m)
    "H^E and the M - 1 powers below it; behind it in the table, by 64 words, both words' sum of each"
    (loop for i from (* 2 (- 32 e)) repeat (* 2 m) collect `(aref *ghash-powers* ,i)))
  (defun ghash-reduce (to low high)
    "the sums of products HIGH LOW, of 256 bits, as 128 bits TO: modulo x^128 + x^127 + x^126 + x^121 + 1, the polynomial
     reflected, which goes by halves"
    (let* ((n (length to)) (r (step-names "R" n)) (s (step-names "S" n)) (poly (loop for i below n collect (if (evenp i) #xC200000000000000 0))))
      `(multiple-value-bind ,r (clmul-low ,@low ,@poly)
         (multiple-value-bind ,s (words-xor ,@(ghash-swapped low) ,@r)
           (multiple-value-bind ,r (clmul-low ,@s ,@poly)
             (multiple-value-setq ,to (words-xor3 ,@(ghash-swapped s) ,@r ,@high)))))))

  ;; as many times M blocks at P as N has, each M times H^M .. H^1 and the state before them times H^M, summed. A block takes
  ;; three products of 64 bits (Karatsuba's: the middle one is (x0 + x1) (k0 + k1) less the others). The state stays the 256
  ;; bits Z3 .. Z0 of a sum until the last, its low half times J, which is H^M reduced as if it were a low half: so the next M
  ;; blocks wait for its products alone, never for a reduction
  (defun ghash-times (m)
    (let ((ws (step-names "W" (* 2 m))) (xs (step-names "X" (* 2 m))) (ls (step-names "L" (* 2 m))) (hs (step-names "H" (* 2 m)))
          (ms (step-names "M" (* 2 m))) (ss (step-names "S" (* 2 m))) (powers (ghash-power m m)))
      (flet ((sum (v)
               "the values V of all blocks added into the first one's"
               (loop for h = (floor m 2) then (floor h 2) while (>= h 1)
                     collect `(multiple-value-setq ,(subseq v 0 (* 2 h)) (words-xor ,@(subseq v 0 (* 2 h)) ,@(subseq v (* 2 h) (* 4 h))))))
             (state (to &rest products)
               "the products of the state's two halves side by side, added into TO"
               `(multiple-value-bind (c0 c1 d0 d1) ,(car products)
                  ,@(when (cdr products)
                      `((multiple-value-bind (e0 e1 f0 f1) ,(cadr products) (multiple-value-setq (c0 c1 d0 d1) (words-xor c0 c1 d0 d1 e0 e1 f0 f1)))))
                  (multiple-value-setq ,to (words-xor3 ,@to c0 c1 d0 d1)))))
        `(when (>= n ,m)
           (let ((k0 ,(first powers)) (k1 ,(second powers)) (j0 0) (j1 0) (z0 0) (z1 0) (z2 y0) (z3 y1))
             (declare (type u64 k0 k1 j0 j1 z0 z1 z2 z3))
             ,(ghash-reduce '(j0 j1) '(k0 k1) '(0 0))
             (loop do
               (with-step-words (64 p ,@ws)
                 (let ,(loop for (a b) on ws by #'cddr for (x y) on xs by #'cddr collect `(,x (bswap 64 ,b)) collect `(,y (bswap 64 ,a)))
                   (declare (type u64 ,@xs))
                   (multiple-value-bind ,ss (words-xor ,@xs ,@(ghash-swapped xs))
                     (multiple-value-bind ,ls (clmul-low ,@xs ,@powers)
                       (multiple-value-bind ,hs (clmul-high ,@xs ,@powers)
                         (multiple-value-bind ,ms (clmul-low ,@ss ,@(ghash-power (- m 32) m))
                           ,@(sum ls) ,@(sum hs) ,@(sum ms)
                           (multiple-value-setq (m0 m1) (words-xor3 m0 m1 l0 l1 h0 h1))
                           ,(state '(m0 m1) '(clmul-cross z2 z3 z0 z1 k0 k1 j0 j1) '(clmul-cross k0 k1 j0 j1 z2 z3 z0 z1))
                           (multiple-value-setq (l0 l1) (words-xor l0 l1 0 m0))
                           (multiple-value-setq (h0 h1) (words-xor h0 h1 m1 0))
                           ,(state '(l0 l1) '(clmul-low z2 z3 z0 z1 k0 k1 j0 j1))
                           ,(state '(h0 h1) '(clmul-high z2 z3 z0 z1 k0 k1 j0 j1))
                           (setq z0 l0 z1 l1 z2 h0 z3 h1)))))))
               (setq p (+ p ,(* 16 m)) n (- n ,m))
               (when (< n ,m) (return)))
             ,(ghash-reduce '(y0 y1) '(z0 z1) '(z2 z3)))))))

  (defun ghash-powers-to (m)
    "the powers of H up to H^M into the table, when it does not have them yet: H^(E+8) is H^E times H^8, eight at once"
    (let ((ls (step-names "L" 16)) (hs (step-names "H" 16)) (ms (step-names "M" 16)) (cs (step-names "C" 16)) (to (step-names "K" 16)))
      `(when (and (>= n ,m) (< *ghash-far* ,m))
         ,@(loop for e from 16 to m by 8
                 collect (let ((a (ghash-power (- e 8) 8)) (b (loop repeat 8 append (ghash-power 8 1))))
                           `(let ,(mapcar (lambda (k) (list k 0)) to)
                              (declare (type u64 ,@to))
                              (multiple-value-bind ,ls (clmul-low ,@a ,@b)
                                (multiple-value-bind ,hs (clmul-high ,@a ,@b)
                                  (multiple-value-bind ,ms (clmul-cross ,@a ,@b)
                                    (multiple-value-bind ,cs (clmul-cross ,@b ,@a)
                                      (multiple-value-setq ,ms (words-xor ,@ms ,@cs))
                                      (multiple-value-setq ,ls (words-xor ,@ls ,@(loop for (x) on ms by #'cddr collect 0 collect x)))
                                      (multiple-value-setq ,hs (words-xor ,@hs ,@(loop for (nil y) on ms by #'cddr collect y collect 0)))
                                      ,(ghash-reduce to ls hs)))))
                              (setf ,@(loop for place in (ghash-power e 8) for k in to append (list place k))
                                    ,@(loop for (p0 p1) on (ghash-power (- e 32) 8) by #'cddr for (k0 k1) on to by #'cddr
                                            append `(,p0 (logxor ,k0 ,k1) ,p1 (logxor ,k0 ,k1)))))))
         (setq *ghash-far* ,m)))))

;; NBLOCKS blocks at guest EA into *ghash-state*. Twice as many at once as the host has products under way, so that what the
;; state costs, whose products wait for each other, is a small part; then eight, four and one
(define-kernel ghash-blocks (ea nblocks)
  (declare (type u32 ea nblocks))
  (if-step clmul-low
    (let ((y1 (ghash-pack-be64 *ghash-state* 0)) (y0 (ghash-pack-be64 *ghash-state* 8)) (p ea) (n nblocks))
      (declare (type u64 y1 y0) (type u32 p n))
      (with-step-side (side clmul-low)
        (let ((most (min 32 (max 8 (* 2 side)))))
          `(progn ,@(when (> most 8) (list (ghash-powers-to most)))
                  ,@(mapcar #'ghash-times (remove-duplicates (list most 8 4 1))))))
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
