;;;; aes-gcm.lisp - AES-GCM (NIST SP 800-38D) over guest memory: counter mode and GHASH in one pass.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (aes-gcm-encrypt iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea) and aes-gcm-decrypt work in place with the key of
;;;; AES-SET-KEY, any length of IV, additional data and data; decryption gives 1 when the tag is right, else 0, with the data
;;;; zeroed. The payload is a kernel of the parts that AES-CTR (aes-modes.lisp) and GHASH (crc-modes.lisp) are made of, eight
;;;; blocks of the one and then of the other: a host with instructions for both does them side by side.

(in-package :lib)

(declaim (type u32 *gcm-key-ready* *gcm-cached-bits*)
         (type (simple-array (unsigned-byte 8) (32)) *gcm-cached-key*)
         (type (simple-array (unsigned-byte 8) (16)) *gcm-j0* *gcm-ctr* *gcm-tag-mask* *gcm-len-blk* *gcm-tail-blk*))
(defparameter *gcm-key-ready* 0)
(defparameter *gcm-cached-bits* 0)
(defparameter *gcm-cached-key* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gcm-j0*       (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gcm-ctr*      (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gcm-tag-mask* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gcm-len-blk*  (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gcm-tail-blk* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

;;; ---- NIST SP 800-38D helpers: H caching, inc_32 ---------------------------------------------

(defun gcm-ensure-subkey ()
  "Ensure GHASH subkey H = AES_K(0^128) and Shoup/HW GHASH tables match the active AES key."
  (let ((same *gcm-key-ready*))
    (declare (type u32 same))
    (when (/= *gcm-cached-bits* *aes-key-bits*) (setq same 0))
    (when (= same 1)
      (let ((n (ash (the u32 *aes-key-bits*) -3)))
        (declare (type u32 n))
        (dotimes (i n)
          (when (/= (aref *aes-key* i) (aref *gcm-cached-key* i))
            (setq same 0)))))
    (when (= same 0)
      (let ((n (ash (the u32 *aes-key-bits*) -3)))
        (declare (type u32 n))
        (dotimes (i n)
          (setf (aref *gcm-cached-key* i) (aref *aes-key* i))))
      (setq *gcm-cached-bits* *aes-key-bits*
            *gcm-key-ready* 1)
      ;; H = AES_K(0^128)
      (dotimes (i 16) (setf (aref *aes-state* i) 0))
      (aes-encrypt-state)
      (dotimes (i 16) (setf (aref *ghash-h* i) (aref *aes-state* i)))
      (ghash-build-tables)))
  nil)

(defun gcm-inc32-add (dst src delta)
  "Copy 16-byte counter SRC to DST and add DELTA modulo 2^32 to the big-endian rightmost 32 bits."
  (declare (type (simple-array (unsigned-byte 8) (16)) dst src)
           (type u32 delta))
  (dotimes (i 12) (setf (aref dst i) (aref src i)))
  (let* ((c (logior (ash (the u32 (aref src 12)) 24)
                    (ash (the u32 (aref src 13)) 16)
                    (ash (the u32 (aref src 14)) 8)
                    (the u32 (aref src 15))))
         (nc (wrap 32 (+ c delta))))
    (declare (type u32 c nc))
    (setf (aref dst 12) (ldb (byte 8 24) nc)
          (aref dst 13) (ldb (byte 8 16) nc)
          (aref dst 14) (ldb (byte 8 8) nc)
          (aref dst 15) (ldb (byte 8 0) nc)))
  nil)

(defun gcm-aes-encrypt-buf (dst src)
  "Encrypt 16-byte array SRC under active AES key into 16-byte array DST."
  (declare (type (simple-array (unsigned-byte 8) (16)) dst src))
  (dotimes (i 16) (setf (aref *aes-state* i) (aref src i)))
  (aes-encrypt-state)
  (dotimes (i 16) (setf (aref dst i) (aref *aes-state* i)))
  nil)

(defun gcm-ghash-1block-arr (blk)
  "Absorb one 16-byte array BLK into *ghash-state* using the active 4-bit Shoup table."
  (declare (type (simple-array (unsigned-byte 8) (16)) blk))
  (let ((xhi (logxor (ghash-pack-be64 *ghash-state* 0) (ghash-pack-be64 blk 0)))
        (xlo (logxor (ghash-pack-be64 *ghash-state* 8) (ghash-pack-be64 blk 8))))
    (declare (type u64 xhi xlo))
    (ghash-mul-block-sw xhi xlo)
    (ghash-unpack-be64 *ghash-state* 0 *ghash-mul-hi*)
    (ghash-unpack-be64 *ghash-state* 8 *ghash-mul-lo*))
  nil)

(defun gcm-put-u64-be (arr off v)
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

(defun gcm-compute-j0 (iv-ea iv-len)
  "Compute NIST SP 800-38D initial counter block J0 into *gcm-j0*."
  (declare (type u32 iv-ea iv-len))
  (if (= iv-len 12)
      (progn
        (dotimes (i 12) (setf (aref *gcm-j0* i) (mem-read 8 (+ iv-ea i))))
        (setf (aref *gcm-j0* 12) 0
              (aref *gcm-j0* 13) 0
              (aref *gcm-j0* 14) 0
              (aref *gcm-j0* 15) 1))
      (progn
        (ghash-reset)
        (when (> iv-len 0) (ghash-update iv-ea iv-len))
        (gcm-put-u64-be *gcm-len-blk* 0 0)
        (gcm-put-u64-be *gcm-len-blk* 8 (ash (the u64 iv-len) 3))
        (gcm-ghash-1block-arr *gcm-len-blk*)
        (dotimes (i 16) (setf (aref *gcm-j0* i) (aref *ghash-state* i)))))
  nil)

(defun gcm-finish-tag (aad-len data-len)
  "Finalize GHASH with [len(A)_64 || len(C)_64] and XOR with AES_K(J0) -> *gcm-tag-mask*."
  (declare (type u32 aad-len data-len))
  (gcm-put-u64-be *gcm-len-blk* 0 (ash (the u64 aad-len) 3))
  (gcm-put-u64-be *gcm-len-blk* 8 (ash (the u64 data-len) 3))
  (gcm-ghash-1block-arr *gcm-len-blk*)
  (gcm-aes-encrypt-buf *gcm-tag-mask* *gcm-j0*)
  (dotimes (i 16)
    (setf (aref *gcm-tag-mask* i)
          (logxor (aref *gcm-tag-mask* i) (aref *ghash-state* i))))
  nil)

;;; ---- the payload ----------------------------------------------------------------------------

;; N whole blocks at guest EA through counter mode, CTR's last word going on by N modulo 2^32, and the ciphertext, which is
;; there before (decryption) or after, into *ghash-state*. Without a carry-less product GHASH is a table, by itself
(defmacro define-aes-gcm-blocks (name &rest order)
  `(define-kernel ,name (rk nr ctr ea n)
     (declare (type (simple-array u32 (60)) rk) (type (simple-array (unsigned-byte 8) (16)) ctr) (type u32 nr ea n))
     (let ((c0 (aes-word ctr 0)) (c1 (aes-word ctr 1)) (c2 (aes-word ctr 2)) (c3 (bswap 32 (aes-word ctr 3))))
       (declare (type u32 c0 c1 c2 c3))
       (if-step clmul-low
         (let ((y1 (ghash-pack-be64 *ghash-state* 0)) (y0 (ghash-pack-be64 *ghash-state* 8)) (p ea) (left n))
           (declare (type u64 y1 y0) (type u32 p left))
           (macrolet ((ctr-part (m) `(aes-ctr-some (c0 c1 c2 c3) rk nr ,m p))
                      (ghash-part (m) `(ghash-some (y1 y0) ,m p)))
             (loop while (>= left 8) do ,@(loop for o in order collect `(,o 8)) (setq p (+ p 128) left (- left 8)))
             (loop while (> left 0) do ,@(loop for o in order collect `(,o 1)) (setq p (+ p 16) left (- left 1))))
           (ghash-unpack-be64 *ghash-state* 0 y1)
           (ghash-unpack-be64 *ghash-state* 8 y0))
         (macrolet ((ctr-part () `(dotimes (i n) (aes-ctr-some (c0 c1 c2 c3) rk nr 1 (+ ea (* 16 i)))))
                    (ghash-part () `(ghash-blocks ea n)))
           ,@(mapcar #'list order)))
       (aes-put-words ctr c0 c1 c2 (bswap 32 c3)))
     nil))
(define-aes-gcm-blocks aes-gcm-encrypt-blocks ctr-part ghash-part)
(define-aes-gcm-blocks aes-gcm-decrypt-blocks ghash-part ctr-part)

(defun gcm-payload (encrypt-p ea n)
  "the N bytes at EA encrypted or decrypted, their ciphertext in *ghash-state*, zeros behind a last block that is not whole"
  (declare (type u32 encrypt-p ea n))
  (let* ((whole (logand n #xFFFFFFF0)) (p (+ ea whole)) (left (- n whole)))
    (declare (type u32 whole p left))
    (if (= encrypt-p 1)
        (aes-gcm-encrypt-blocks *aes-rk* *aes-rounds* *gcm-ctr* ea (ash n -4))
        (aes-gcm-decrypt-blocks *aes-rk* *aes-rounds* *gcm-ctr* ea (ash n -4)))
    (when (> left 0)
      (gcm-aes-encrypt-buf *gcm-tail-blk* *gcm-ctr*)
      (dotimes (i 16)
        (if (< i left)
            (let* ((in (mem-read 8 (+ p i))) (out (logxor in (aref *gcm-tail-blk* i))))
              (declare (type (unsigned-byte 8) in out))
              (mem-write 8 (+ p i) out)
              (setf (aref *gcm-tail-blk* i) (if (= encrypt-p 1) out in)))
            (setf (aref *gcm-tail-blk* i) 0)))
      (gcm-ghash-1block-arr *gcm-tail-blk*)))
  nil)

(defun gcm-run (encrypt-p iv-ea iv-len aad-ea aad-len data-ea data-len)
  "the whole of it but the tag's comparison: the tag in *gcm-tag-mask*"
  (declare (type u32 encrypt-p iv-ea iv-len aad-ea aad-len data-ea data-len))
  (gcm-ensure-subkey)
  (gcm-compute-j0 iv-ea iv-len)
  (gcm-inc32-add *gcm-ctr* *gcm-j0* 1)
  (ghash-reset)
  (when (> aad-len 0) (ghash-update aad-ea aad-len))
  (gcm-payload encrypt-p data-ea data-len)
  (gcm-finish-tag aad-len data-len))

(defun aes-gcm-encrypt (iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea)
  "AES-GCM encryption in place with the key of AES-SET-KEY; the 16-byte tag to TAG-EA. Returns 1."
  (declare (type u32 iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea))
  (gcm-run 1 iv-ea iv-len aad-ea aad-len data-ea data-len)
  (dotimes (i 16) (mem-write 8 (+ tag-ea i) (aref *gcm-tag-mask* i)))
  1)

(defun aes-gcm-decrypt (iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea)
  "AES-GCM decryption in place; the tag at TAG-EA is compared in constant time. Returns 1 when it is right, else 0 with the
   data zeroed."
  (declare (type u32 iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea))
  (gcm-run 0 iv-ea iv-len aad-ea aad-len data-ea data-len)
  (let ((diff 0))
    (declare (type u32 diff))
    (dotimes (i 16)
      (setq diff (logior diff (logxor (aref *gcm-tag-mask* i) (mem-read 8 (+ tag-ea i))))))
    (if (= diff 0)
        1
        (progn
          (dotimes (i data-len) (mem-write 8 (+ data-ea i) 0))
          0))))
