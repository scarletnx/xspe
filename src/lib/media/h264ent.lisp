;;;; h264ent.lisp - H.264 derived header parsers, CAVLC, and CABAC entropy decoders ([H264] Ch. 7, 9).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Annex-B framing, NAL RBSP unescaping, SPS, PPS, and slice-header parsers are derived at
;;;; compile time from src/lib/mediafmt/h264.lisp via src/lib/media/mfmt.lisp. CAVLC uses
;;;; compile-time 2-level O(1) VLC LUTs (h264tab.lisp); CABAC uses register-hoisted 128-state
;;;; arithmetic decoding with buffered 16-bit refill.

(in-package :lib)

;;; ---- Derived bitstream framing, unescaping & header parsers (from mediafmt/h264.lisp) -------

(define-media-start-code-next h264-annexb-next h264-annexb)
(define-media-unescape h264-nal-unescape h264-nal-unit)
(define-media-syntax-parser mfmt-parse-h264-rbsp-trailing-bits h264-rbsp-trailing-bits)
(define-media-syntax-parser mfmt-parse-h264-hrd h264-hrd)
(define-media-syntax-parser h264-parse-nal h264-nal-unit :prefix "H264-NAL")
(define-media-syntax-parser h264-parse-sps h264-sps :prefix "H264-SPS")
(define-media-syntax-parser h264-parse-pps h264-pps :prefix "H264-PPS")
(define-media-syntax-parser h264-parse-sh  h264-slice-header :prefix "H264-SH")

;;; ---- Shared RBSP buffer + fast 64-bit CAVLC bit reader --------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) *h264-rbsp*)
         (type u32 *h264-bs-byte* *h264-bs-end* *h264-bs-cnt* *h264-bs-rbsp-end* *h264-bs-bits-total*)
         (type u64 *h264-bs-buf*)
         (type (simple-array (signed-byte 32) (16)) *h264-cavlc-lvl*)
         (type (simple-array (unsigned-byte 8) (16)) *h264-cavlc-run*))

(defparameter *h264-rbsp* (make-array +media-stage-cap+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *h264-bs-byte* 0)
(defparameter *h264-bs-end* 0)
(defparameter *h264-bs-cnt* 0)
(defparameter *h264-bs-rbsp-end* 0)
(defparameter *h264-bs-bits-total* 0)
(defparameter *h264-bs-buf* 0)
(defparameter *h264-cavlc-lvl* (make-array 16 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *h264-cavlc-run* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defmacro h264-with-bs (&body body)
  "Hoist 64-bit CAVLC bit reader state into 3 local registers across BODY."
  `(let ((bs-buf *h264-bs-buf*)
         (bs-cnt *h264-bs-cnt*)
         (bs-pos *h264-bs-byte*))
     (declare (type u64 bs-buf) (type u32 bs-cnt bs-pos))
     (prog1 (block h264-bs-done ,@body)
       (setq *h264-bs-buf* bs-buf
             *h264-bs-cnt* bs-cnt
             *h264-bs-byte* bs-pos))))

(defmacro h264-bs-refill-local ()
  "Refill 32 bits (4 BE bytes) into 64-bit top-aligned BS-BUF when BS-CNT <= 32 (zero kit_u128)."
  `(when (<= bs-cnt 32)
     (when (<= bs-pos (- +media-stage-cap+ 4))
       (let* ((w32 (logior (wrap 32 (ash (the u32 (aref *h264-rbsp* bs-pos)) 24))
                           (wrap 32 (ash (the u32 (aref *h264-rbsp* (+ bs-pos 1))) 16))
                           (wrap 32 (ash (the u32 (aref *h264-rbsp* (+ bs-pos 2))) 8))
                           (the u32 (aref *h264-rbsp* (+ bs-pos 3)))))
              (lsh (logand (wrap 32 (- 32 bs-cnt)) 63)))
         (declare (type u32 w32 lsh))
         (setq bs-buf (wrap 64 (logior bs-buf (wrap 64 (ash (the u64 w32) lsh))))
               bs-pos (wrap 32 (+ bs-pos 4)))))
     (setq bs-cnt (wrap 32 (+ bs-cnt 32)))))

(defmacro h264-bs-read1-local ()
  `(progn
     (when (= bs-cnt 0) (h264-bs-refill-local))
     (let ((b (the u32 (ash bs-buf -63))))
       (declare (type u32 b))
       (setq bs-buf (wrap 64 (ash bs-buf 1))
             bs-cnt (wrap 32 (- bs-cnt 1)))
       b)))

(defmacro h264-bs-drop-local (n)
  `(let ((dn ,n))
     (declare (type u32 dn))
     (setq bs-buf (wrap 64 (ash bs-buf dn))
           bs-cnt (wrap 32 (- bs-cnt dn)))))

(defmacro h264-bs-read-n-local (n)
  "Read N (1..31) bits from top of BS-BUF with constant-shift dispatch (zero kit_s128)."
  `(let ((rn ,n))
     (declare (type u32 rn))
     (when (< bs-cnt rn) (h264-bs-refill-local))
     (let* ((hi (the u32 (ash bs-buf -32)))
            (v (case rn
                 (1 (ash hi -31))  (2 (ash hi -30))  (3 (ash hi -29))  (4 (ash hi -28))
                 (5 (ash hi -27))  (6 (ash hi -26))  (7 (ash hi -25))  (8 (ash hi -24))
                 (9 (ash hi -23))  (10 (ash hi -22)) (11 (ash hi -21)) (12 (ash hi -20))
                 (13 (ash hi -19)) (14 (ash hi -18)) (15 (ash hi -17)) (16 (ash hi -16))
                 (t (the u32 (ash bs-buf (- (the s32 (- 64 rn)))))))))
       (declare (type u32 hi v))
       (setq bs-buf (wrap 64 (ash bs-buf rn))
             bs-cnt (wrap 32 (- bs-cnt rn)))
       v)))

(defmacro h264-cavlc-vlc-local (tidx)
  "Inline 2-level O(1) CAVLC VLC lookup inside H264-WITH-BS."
  `(progn
     (when (< bs-cnt 16) (h264-bs-refill-local))
     (let* ((root (aref *h264-cavlc-roots* ,tidx))
            (p8 (the u32 (ash bs-buf -56)))
            (e (aref *h264-cavlc-lut* (+ root p8))))
       (declare (type u32 root p8) (type s32 e))
       (if (> e 0)
           (let ((bits (logand e #xFF)))
             (declare (type u32 bits))
             (h264-bs-drop-local bits)
             (the u32 (ash e -8)))
           (if (< e 0)
               (progn
                 (h264-bs-drop-local 8)
                 (let* ((sub (the u32 (- e)))
                        (p8b (the u32 (ash bs-buf -56)))
                        (e2 (aref *h264-cavlc-lut* (+ sub p8b)))
                        (bits (logand e2 #xFF)))
                   (declare (type u32 sub p8b bits) (type s32 e2))
                   (when (> bits 0) (h264-bs-drop-local bits))
                   (the u32 (ash e2 -8))))
               0)))))

(defun h264-bs-init (bit-pos rbsp-bytes)
  "Initialize fast CAVLC bit reader at BIT-POS within *H264-RBSP*[0..RBSP-BYTES)."
  (declare (type u32 bit-pos rbsp-bytes))
  (let ((pad-end (if (< (+ rbsp-bytes 16) +media-stage-cap+) (+ rbsp-bytes 16) +media-stage-cap+)))
    (declare (type u32 pad-end))
    (loop for i from rbsp-bytes below pad-end do
      (setf (aref *h264-rbsp* i) 0)))
  (let* ((byte-pos (ash bit-pos -3))
         (skip (logand bit-pos 7)))
    (declare (type u32 byte-pos skip))
    (setq *h264-bs-byte* byte-pos
          *h264-bs-end* rbsp-bytes
          *h264-bs-cnt* 0
          *h264-bs-buf* 0
          *h264-bs-bits-total* (ash rbsp-bytes 3)
          *h264-bs-rbsp-end* 0)
    (h264-with-bs
      (h264-bs-refill-local)
      (h264-bs-refill-local)
      (when (> skip 0)
        (setq bs-buf (wrap 64 (ash bs-buf skip))
              bs-cnt (wrap 32 (- bs-cnt skip))))
      0))
  nil)

(defun h264-bs-pos ()
  "Current bit offset in *H264-RBSP*."
  (wrap 32 (- (ash *h264-bs-byte* 3) *h264-bs-cnt*)))

(defun h264-bs-read (n)
  (declare (type u32 n))
  (when (= n 0) (return-from h264-bs-read 0))
  (h264-with-bs (h264-bs-read-n-local n)))

(defun h264-bs-read1 ()
  (h264-with-bs (h264-bs-read1-local)))

(defun h264-bs-align ()
  (let ((rem (logand (h264-bs-pos) 7)))
    (declare (type u32 rem))
    (when (/= rem 0)
      (h264-with-bs (h264-bs-drop-local (- 8 rem)) 0)))
  nil)

(defmacro h264-bs-clz-consume-local ()
  "Count & consume leading zero bits + terminating 1 bit from BS-BUF via O(1) *H264-CLZ8* LUT."
  `(let ((lz 0))
     (declare (type u32 lz))
     (h264-bs-refill-local)
     (loop
       (let ((c (the u32 (aref *h264-clz8* (the u32 (ash bs-buf -56))))))
         (declare (type u32 c))
         (if (< c 8)
             (progn
               (setq lz (+ lz c))
               (h264-bs-drop-local (+ c 1))
               (return))
             (progn
               (setq lz (+ lz 8))
               (h264-bs-drop-local 8)
               (when (>= lz 31) (return))
               (h264-bs-refill-local)))))
     lz))

(defun h264-bs-ue ()
  "Read unsigned Exp-Golomb ue(v) from register-hoisted bit reader via O(1) CLZ8."
  (h264-with-bs
    (let ((z (h264-bs-clz-consume-local)))
      (declare (type u32 z))
      (if (= z 0)
          0
          (wrap 32 (+ (- (wrap 32 (ash (the u32 1) (logand z 31))) 1) (h264-bs-read-n-local z)))))))

(defun h264-bs-se ()
  "Read signed Exp-Golomb se(v) from register-hoisted bit reader."
  (let ((k (h264-bs-ue)))
    (declare (type u32 k))
    (if (/= (logand k 1) 0)
        (the s32 (ash (+ k 1) -1))
        (h264-s32- (the s32 (ash k -1))))))

(defun h264-bs-more-rbsp ()
  "Return T if bits remain before RBSP stop bit ([H264] 7.2)."
  (when (= *h264-bs-rbsp-end* 0)
    (let ((i *h264-bs-bits-total*))
      (declare (type u32 i))
      (loop while (and (> i 0)
                       (= (logand (ash (aref *h264-rbsp* (ash (- i 1) -3))
                                       (- (the s32 (- 7 (logand (- i 1) 7)))))
                                  1)
                          0)) do
        (setq i (- i 1)))
      (setq *h264-bs-rbsp-end* i)))
  (and (> *h264-bs-rbsp-end* 0) (< (+ (h264-bs-pos) 1) *h264-bs-rbsp-end*)))

;;; ---- CAVLC Residual Block Decoder ([H264] 9.2) ----------------------------------------------

(defmacro h264-cavlc-decode-core (nc max-coeff)
  "Decode CAVLC levels into *H264-CAVLC-LVL*[0..tc-1] and runs into *H264-CAVLC-RUN*[0..tc-1]
   inside H264-WITH-BS. Evaluates to TotalCoeff (0..16)."
  `(block h264-cv-core
     (let* ((ct-sym (cond ((< ,nc 0) (h264-cavlc-vlc-local 4))
                          ((< ,nc 2) (h264-cavlc-vlc-local 0))
                          ((< ,nc 4) (h264-cavlc-vlc-local 1))
                          ((< ,nc 8) (h264-cavlc-vlc-local 2))
                          (t (let ((v (h264-bs-read-n-local 6)))
                               (declare (type u32 v))
                               (if (= v 3) 0 (+ (ash (+ (ash v -2) 1) 2) (logand v 3)))))))
            (tc (ash ct-sym -2))
            (t1 (logand ct-sym 3)))
       (declare (type u32 ct-sym tc t1))
       (when (or (= tc 0) (> tc ,max-coeff))
         (return-from h264-cv-core 0))
       (let ((suf-len (if (and (> tc 10) (< t1 3)) 1 0)))
         (declare (type u32 suf-len))
         (when (> t1 0)
           (when (< bs-cnt t1) (h264-bs-refill-local))
           (dotimes (i t1)
             (let ((b (the u32 (ash bs-buf -63))))
               (declare (type u32 b))
               (setq bs-buf (wrap 64 (ash bs-buf 1))
                     bs-cnt (wrap 32 (- bs-cnt 1)))
               (setf (aref *h264-cavlc-lvl* i) (if (= b 0) 1 -1)))))
         (loop for i from t1 below tc do
           (let ((pfx (h264-bs-clz-consume-local)))
             (declare (type u32 pfx))
             (let* ((lss (cond ((and (= pfx 14) (= suf-len 0)) 4)
                               ((>= pfx 15) (if (>= suf-len 12) suf-len 12))
                               (t suf-len)))
                    (lsuf (if (> lss 0) (h264-bs-read-n-local lss) 0))
                    (lcode (wrap 32 (+ (wrap 32 (ash (if (< pfx 15) pfx 15) (logand suf-len 31))) lsuf))))
               (declare (type u32 lss lsuf lcode))
               (when (and (>= pfx 15) (= suf-len 0))
                 (setq lcode (wrap 32 (+ lcode 15))))
               (when (>= pfx 16)
                 (setq lcode (wrap 32 (+ lcode (wrap 32 (- (wrap 32 (ash (the u32 1) (logand (- pfx 3) 31))) 4096))))))
               (when (and (= i t1) (< t1 3))
                 (setq lcode (wrap 32 (+ lcode 2))))
               (let ((lvl (if (= (logand lcode 1) 0)
                              (the s32 (ash (+ lcode 2) -1))
                              (h264-s32- (the s32 (ash (+ lcode 1) -1))))))
                 (declare (type s32 lvl))
                 (setf (aref *h264-cavlc-lvl* i) lvl)
                 (when (= suf-len 0) (setq suf-len 1))
                 (let ((alvl (h264-abs lvl)))
                   (declare (type s32 alvl))
                   (when (and (< suf-len 6) (> alvl (the s32 (wrap 32 (ash (the u32 3) (logand (- suf-len 1) 7))))))
                     (setq suf-len (+ suf-len 1)))))))))
       (let ((zeros-left 0))
         (declare (type u32 zeros-left))
         (when (< tc ,max-coeff)
           (setq zeros-left (if (= ,max-coeff 4)
                                (h264-cavlc-vlc-local (+ 20 (- tc 1)))
                                (h264-cavlc-vlc-local (+ 5 (- tc 1))))))
         (dotimes (i (- tc 1))
           (if (> zeros-left 0)
               (let* ((rtab (if (> zeros-left 6) 29 (+ 23 (- zeros-left 1))))
                      (rb (h264-cavlc-vlc-local rtab)))
                 (declare (type u32 rtab rb))
                 (setf (aref *h264-cavlc-run* i) (wrap 8 rb))
                 (setq zeros-left (if (>= zeros-left rb) (- zeros-left rb) 0)))
               (setf (aref *h264-cavlc-run* i) 0)))
         (setf (aref *h264-cavlc-run* (- tc 1)) (wrap 8 zeros-left)))
       tc)))

(defun h264-cavlc-decode-block (nc max-coeff start-idx out-coeffs stride-step)
  "Decode one CAVLC residual block ([H264] 9.2) into OUT-COEFFS at scan positions
   (+ START-IDX (* scan-pos STRIDE-STEP)), un-dequantized. Returns TotalCoeff (0..16)."
  (declare (type s32 nc) (type u32 max-coeff start-idx stride-step))
  (let ((tc (h264-with-bs (h264-cavlc-decode-core nc max-coeff))))
    (declare (type u32 tc))
    (when (> tc 0)
      (let ((coeff-num 0))
        (declare (type u32 coeff-num))
        (loop for i from (- tc 1) downto 0 do
          (setq coeff-num (+ coeff-num (aref *h264-cavlc-run* i)))
          (let ((pos (+ start-idx (* coeff-num stride-step))))
            (declare (type u32 pos))
            (when (< pos (length out-coeffs))
              (setf (aref out-coeffs pos) (aref *h264-cavlc-lvl* i))))
          (setq coeff-num (+ coeff-num 1)))))
    tc))

(defmacro h264-cavlc-res-dq4-local (nc max-coeff start-idx qdiv dq-base out-raster)
  "Register-hoisted fused CAVLC 4x4 decode + pre-shifted dequant inside H264-WITH-BS."
  `(block h264-cvdq-done
     (let ((tc (h264-cavlc-decode-core ,nc ,max-coeff)))
       (declare (type u32 tc))
       (when (= tc 0) (return-from h264-cvdq-done 0))
       (let ((dc-only (and (= ,start-idx 0) (= tc 1) (= (aref *h264-cavlc-run* 0) 0))))
         (when dc-only
           (let* ((lvl (aref *h264-cavlc-lvl* 0))
                  (sc (aref *h264-dq4-val* (logand ,dq-base #x1FFF))))
             (declare (type s32 lvl sc))
             (setq *h264-last-dc* (if (>= ,qdiv 4)
                                      (sext 32 (wrap 32 (* lvl sc)))
                                      (h264-dq4-scale-lo lvl sc ,qdiv)))
             (return-from h264-cvdq-done -1)))
         (dotimes (k 16)
           (declare (independent))
           (setf (aref ,out-raster k) 0))
         (let ((coeff-num 0))
           (declare (type u32 coeff-num))
           (loop for i from (- tc 1) downto 0 do
             (setq coeff-num (+ coeff-num (aref *h264-cavlc-run* i)))
             (let* ((spos (logand (+ ,start-idx coeff-num) 15))
                    (lvl (aref *h264-cavlc-lvl* i))
                    (sc (aref *h264-dq4-val* (logand (+ ,dq-base spos) #x1FFF)))
                    (dq (if (>= ,qdiv 4)
                            (cond ((= lvl 1) sc)
                                  ((= lvl -1) (h264-s32- sc))
                                  (t (sext 32 (wrap 32 (* lvl sc)))))
                            (h264-dq4-scale-lo lvl sc ,qdiv))))
               (declare (type u32 spos) (type s32 lvl sc dq))
               (setf (aref ,out-raster (logand (aref *h264-zigzag-4x4* spos) 15)) dq))
             (setq coeff-num (+ coeff-num 1))))
         (the s32 tc)))))

(defun h264-cavlc-res-dq4 (nc max-coeff start-idx qp sl-idx out-raster)
  "Fused CAVLC 4x4 decode + scan-order dequant directly into raster OUT-RASTER[0..15].
   Returns 0 if empty, -1 if DC-only (*H264-LAST-DC* set), or >0 (TotalCoeff)."
  (declare (type s32 nc) (type u32 max-coeff start-idx qp sl-idx)
           (type (simple-array (signed-byte 32) (16)) out-raster))
  (let* ((qp6 (logand qp 63))
         (qdiv (the u32 (aref *h264-qp-div* qp6)))
         (dq-base (+ (ash sl-idx 10) (ash qp6 4))))
    (declare (type u32 qp6 qdiv dq-base))
    (h264-with-bs
      (h264-cavlc-res-dq4-local nc max-coeff start-idx qdiv dq-base out-raster))))

;;; ---- Sentinel-Bit Register-Hoisted CABAC Arithmetic Engine ([H264] 9.3) ---------------------
;;; Bit layout of 64-bit *H264-CAB-LOW* (ZERO bit-counter register!):
;;;   bit 63       : 0 headroom (temporarily 1 during DecodeBypass << 1)
;;;   bits 62..54  : 9-bit codIOffset (0 <= codIOffset < codIRange <= 510)
;;;   bits 53..k+1 : buffered bitstream bits (>= 22 bits at entry to every bin)
;;;   bit k        : sentinel 1 bit (0 <= k <= 31 at entry; refill when (wrap 32 cab-l) == 0)
;;;   bits k-1..0  : all 0

(declaim (type (simple-array (unsigned-byte 8) (512)) *h264-cab-ctx*)
         (type u64 *h264-cab-low*)
         (type u32 *h264-cab-range* *h264-cab-pos* *h264-cab-end*))

(defparameter *h264-cab-ctx*   (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *h264-cab-range* 510)
(defparameter *h264-cab-low*   #x4000)
(defparameter *h264-cab-pos*   0)
(defparameter *h264-cab-end*   0)

(defun h264-cab-load-engine (byte-pos byte-end)
  "Load 9-bit codIOffset (bits 62..54) + 39 buffered bits (bits 53..15) + sentinel 1 (bit 14)."
  (declare (type u32 byte-pos byte-end))
  (let ((pad-end (if (< (+ byte-end 16) +media-stage-cap+) (+ byte-end 16) +media-stage-cap+)))
    (declare (type u32 pad-end))
    (loop for i from byte-end below pad-end do
      (setf (aref *h264-rbsp* i) 0)))
  (let* ((p byte-pos)
         (b0 (if (< p byte-end) (prog1 (the u64 (aref *h264-rbsp* p)) (setq p (+ p 1))) 0))
         (b1 (if (< p byte-end) (prog1 (the u64 (aref *h264-rbsp* p)) (setq p (+ p 1))) 0))
         (b2 (if (< p byte-end) (prog1 (the u64 (aref *h264-rbsp* p)) (setq p (+ p 1))) 0))
         (b3 (if (< p byte-end) (prog1 (the u64 (aref *h264-rbsp* p)) (setq p (+ p 1))) 0))
         (b4 (if (< p byte-end) (prog1 (the u64 (aref *h264-rbsp* p)) (setq p (+ p 1))) 0))
         (b5 (if (< p byte-end) (prog1 (the u64 (aref *h264-rbsp* p)) (setq p (+ p 1))) 0)))
    (declare (type u32 p) (type u64 b0 b1 b2 b3 b4 b5))
    (setq *h264-cab-range* 510
          *h264-cab-low*   (logior (wrap 64 (ash b0 55)) (wrap 64 (ash b1 47)) (wrap 64 (ash b2 39))
                                   (wrap 64 (ash b3 31)) (wrap 64 (ash b4 23)) (wrap 64 (ash b5 15)) #x4000)
          *h264-cab-pos*   p
          *h264-cab-end*   byte-end))
  nil)

(defun h264-cab-init (slice-kind cabac-init-idc slice-qp byte-pos byte-end)
  "Initialize CABAC context models (9.3.1.1) and sentinel-bit 64-bit arithmetic engine (9.3.1.2)."
  (declare (type u32 slice-kind cabac-init-idc byte-pos byte-end)
           (type s32 slice-qp))
  (let* ((qp (h264-clip3 0 51 slice-qp))
         (tbl (if (or (= slice-kind 2) (= slice-kind 4)) 0 (+ 1 (logand cabac-init-idc 3))))
         (base (* tbl 460)))
    (declare (type s32 qp) (type u32 tbl base))
    (dotimes (i 460)
      (declare (independent))
      (let* ((m (the s32 (aref *h264-cabac-init-m* (+ base i))))
             (n (the s32 (aref *h264-cabac-init-n* (+ base i))))
             (pre (h264-clip3 1 126 (+ (ash (* m qp) -4) n))))
        (declare (type s32 m n pre))
        (setf (aref *h264-cab-ctx* i)
              (if (<= pre 63)
                  (wrap 8 (ash (- 63 pre) 1))
                  (wrap 8 (logior (ash (- pre 64) 1) 1)))))))
  (h264-cab-load-engine byte-pos byte-end)
  nil)

(defmacro h264-with-cabac (&body body)
  "Hoist sentinel-bit 64-bit CABAC state into 3 local registers (cab-r, cab-l, cab-p)."
  `(let ((cab-r *h264-cab-range*)
         (cab-l *h264-cab-low*)
         (cab-p *h264-cab-pos*))
     (declare (type u32 cab-r cab-p) (type u64 cab-l))
     (prog1 (block h264-cab-done ,@body)
       (setq *h264-cab-range* cab-r
             *h264-cab-low*   cab-l
             *h264-cab-pos*   cab-p))))

(defmacro h264-cab-refill-local ()
  "Inline 32-bit sentinel refill when (wrap 32 cab-l) == 0; zero bit counter, zero kit_u128."
  `(when (= (wrap 32 cab-l) 0)
     (let* ((s (logand cab-l (wrap 64 (- cab-l))))
            (mul (ash s -32))
            (w32 (if (<= cab-p (- +media-stage-cap+ 4))
                     (prog1 (logior (wrap 32 (ash (the u32 (aref *h264-rbsp* cab-p)) 24))
                                    (wrap 32 (ash (the u32 (aref *h264-rbsp* (+ cab-p 1))) 16))
                                    (wrap 32 (ash (the u32 (aref *h264-rbsp* (+ cab-p 2))) 8))
                                    (the u32 (aref *h264-rbsp* (+ cab-p 3))))
                       (setq cab-p (wrap 32 (+ cab-p 4))))
                     0))
            (w33 (logior (wrap 64 (ash (the u64 w32) 1)) 1)))
       (declare (type u32 w32) (type u64 s mul w33))
       (setq cab-l (logior (logxor cab-l s) (wrap 64 (* w33 mul)))))))

(defmacro h264-cab-bin-local (ctx-idx)
  "Sentinel-bit DecodeDecision(CTX-IDX) ([H264] 9.3.3.2.1):
   direct 512-byte LPS table, speculative MPS pipeline, single refill check, zero kit_u128."
  `(let* ((ci (logand ,ctx-idx 511))
          (st (aref *h264-cab-ctx* ci))
          (q (logand (ash cab-r -6) 3))
          (rlps (aref *h264-cabac-lps* (logand (logior (ash (the u32 st) 2) q) 511)))
          (rmps (wrap 32 (- cab-r (the u32 rlps))))
          (rmps-sh (wrap 64 (ash (the u64 rmps) 54)))
          (bit 0))
     (declare (type u32 ci q rmps bit) (type u8 st rlps) (type u64 rmps-sh))
     (if (< cab-l rmps-sh)
         (progn
           (setq bit (logand st 1))
           (setf (aref *h264-cab-ctx* ci) (if (< st 124) (wrap 8 (+ st 2)) st))
           (let ((ren (< rmps 256)))
             (setq cab-r (if ren (wrap 32 (ash rmps 1)) rmps)
                   cab-l (if ren (wrap 64 (ash cab-l 1)) cab-l))))
         (let ((sh (logand (the u32 (aref *h264-cabac-norm* rlps)) 7)))
           (declare (type u32 sh))
           (setq bit (logxor (logand st 1) 1))
           (setf (aref *h264-cab-ctx* ci) (aref *h264-cabac-lps-next* st))
           (setq cab-l (wrap 64 (ash (wrap 64 (- cab-l rmps-sh)) sh))
                 cab-r (wrap 32 (ash (the u32 rlps) sh)))))
     (h264-cab-refill-local)
     bit))

(defmacro h264-cab-bypass-local ()
  "Branchless sentinel-bit DecodeBypass() ([H264] 9.3.3.2.3, refill off critical path)."
  `(let* ((rsh (wrap 64 (ash (the u64 cab-r) 54)))
          (l1 (wrap 64 (ash cab-l 1)))
          (ge (>= l1 rsh)))
     (declare (type u64 rsh l1))
     (setq cab-l (if ge (wrap 64 (- l1 rsh)) l1))
     (h264-cab-refill-local)
     (if ge 1 0)))

(defmacro h264-cab-term-local ()
  "Sentinel-bit DecodeTerminate() ([H264] 9.3.3.2.4, zero kit_u128)."
  `(progn
     (setq cab-r (wrap 32 (- cab-r 2)))
     (if (>= cab-l (wrap 64 (ash (the u64 cab-r) 54)))
         1
         (progn
           (when (< cab-r 256)
             (setq cab-r (wrap 32 (ash cab-r 1))
                   cab-l (wrap 64 (ash cab-l 1)))
             (h264-cab-refill-local))
           0))))

(declaim (inline h264-cab-bin h264-cab-bypass h264-cab-term))

(defun h264-cab-bin (ctx-idx)
  (declare (type u32 ctx-idx))
  (h264-with-cabac (h264-cab-bin-local ctx-idx)))

(defun h264-cab-bypass ()
  (h264-with-cabac (h264-cab-bypass-local)))

(defun h264-cab-term ()
  (h264-with-cabac (h264-cab-term-local)))

(defun h264-cab-byte-pos ()
  "Byte offset in *H264-RBSP* after DecodeTerminate() = 1 (for I_PCM alignment)."
  (let ((k 0) (v *h264-cab-low*))
    (declare (type u32 k) (type u64 v))
    (loop while (and (< k 54) (= (logand v 1) 0)) do
      (setq v (ash v -1) k (+ k 1)))
    (let* ((buf-bits (if (<= k 53) (- 53 k) 0))
           (unread-bytes (ash (+ buf-bits 1) -3)))
      (declare (type u32 buf-bits unread-bytes))
      (if (>= *h264-cab-pos* unread-bytes) (- *h264-cab-pos* unread-bytes) 0))))

;;; ---- CABAC Syntax Element Decoders ([H264] 9.3.2 & 9.3.3) -----------------------------------

(defun h264-cab-intra-mb-type (ctx-base intra-slice left-i16 top-i16)
  "Decode Intra mb_type (0=I_4x4/8x8, 1..24=I_16x16, 25=I_PCM)."
  (declare (type u32 ctx-base intra-slice left-i16 top-i16))
  (h264-with-cabac
    (let ((base ctx-base))
      (declare (type u32 base))
      (if (/= intra-slice 0)
          (progn
            (when (= (h264-cab-bin-local (+ base left-i16 top-i16)) 0)
              (return-from h264-cab-done 0))
            (setq base (+ base 2)))
          (when (= (h264-cab-bin-local base) 0)
            (return-from h264-cab-done 0)))
      (when (/= (h264-cab-term-local) 0)
        (return-from h264-cab-done 25))
      (let ((mt 1))
        (declare (type u32 mt))
        (when (/= (h264-cab-bin-local (+ base 1)) 0) (setq mt (+ mt 12)))
        (when (/= (h264-cab-bin-local (+ base 2)) 0)
          (setq mt (+ mt 4 (* 4 (h264-cab-bin-local (+ base 2 intra-slice))))))
        (setq mt (+ mt (* 2 (h264-cab-bin-local (+ base 3 intra-slice)))))
        (setq mt (+ mt (h264-cab-bin-local (+ base 3 (* 2 intra-slice)))))
        mt))))

(defun h264-cab-p-mb-type ()
  "Decode P-slice mb_type (0..3 inter, 5..30 intra)."
  (h264-with-cabac
    (if (= (h264-cab-bin-local 14) 0)
        (if (= (h264-cab-bin-local 15) 0)
            (if (= (h264-cab-bin-local 16) 0) 0 3)
            (if (= (h264-cab-bin-local 17) 0) 2 1))
        5)))

(defun h264-cab-b-mb-type (left-nondir top-nondir)
  "Decode B-slice mb_type (0..22 inter, 23 = intra prefix)."
  (declare (type u32 left-nondir top-nondir))
  (h264-with-cabac
    (when (= (h264-cab-bin-local (+ 27 left-nondir top-nondir)) 0)
      (return-from h264-cab-done 0))
    (when (= (h264-cab-bin-local 30) 0)
      (return-from h264-cab-done (+ 1 (h264-cab-bin-local 32))))
    (let ((bits (logior (ash (h264-cab-bin-local 31) 3)
                        (ash (h264-cab-bin-local 32) 2)
                        (ash (h264-cab-bin-local 32) 1)
                        (h264-cab-bin-local 32))))
      (declare (type u32 bits))
      (cond ((< bits 8) (+ bits 3))
            ((= bits 13) 23)
            ((= bits 14) 11)
            ((= bits 15) 22)
            (t (+ 12 (ash (- bits 8) 1) (h264-cab-bin-local 32)))))))

(defun h264-cab-p-sub-mb-type ()
  (h264-with-cabac
    (cond ((/= (h264-cab-bin-local 21) 0) 0)
          ((=  (h264-cab-bin-local 22) 0) 1)
          ((/= (h264-cab-bin-local 23) 0) 2)
          (t 3))))

(defun h264-cab-b-sub-mb-type ()
  (h264-with-cabac
    (when (= (h264-cab-bin-local 36) 0) (return-from h264-cab-done 0))
    (when (= (h264-cab-bin-local 37) 0) (return-from h264-cab-done (+ 1 (h264-cab-bin-local 39))))
    (let ((tp 3))
      (declare (type u32 tp))
      (when (/= (h264-cab-bin-local 38) 0)
        (when (/= (h264-cab-bin-local 39) 0)
          (return-from h264-cab-done (+ 11 (h264-cab-bin-local 39))))
        (setq tp 7))
      (+ tp (ash (h264-cab-bin-local 39) 1) (h264-cab-bin-local 39)))))

(defun h264-cab-ref-idx (cond-a cond-b)
  "Decode ref_idx_lX using context 54..59."
  (declare (type u32 cond-a cond-b))
  (h264-with-cabac
    (let ((ctx (+ cond-a (* 2 cond-b)))
          (ref 0))
      (declare (type u32 ctx ref))
      (loop while (and (< ref 32) (/= (h264-cab-bin-local (+ 54 ctx)) 0)) do
        (setq ref (+ ref 1)
              ctx (+ (ash ctx -2) 4)))
      ref)))

(defmacro h264-cab-mvd-local (ctx-base amvd)
  "Register-hoisted signed mvd_lX component decode inside H264-WITH-CABAC (zero kit_u128)."
  `(block h264-mvd-done
     (let ((c0 (+ ,ctx-base (if (> ,amvd 2) 1 0) (if (> ,amvd 32) 1 0))))
       (declare (type u32 c0))
       (when (= (h264-cab-bin-local c0) 0)
         (return-from h264-mvd-done 0)))
     (let ((mvd 1)
           (cb (+ ,ctx-base 3)))
       (declare (type u32 mvd cb))
       (loop while (and (< mvd 9) (/= (h264-cab-bin-local cb) 0)) do
         (when (< mvd 4) (setq cb (+ cb 1)))
         (setq mvd (+ mvd 1)))
       (when (>= mvd 9)
         (let ((k 3))
           (declare (type u32 k))
           (loop while (and (< k 24) (/= (h264-cab-bypass-local) 0)) do
             (setq mvd (wrap 32 (+ mvd (wrap 32 (ash (the u32 1) (logand k 31)))))
                   k (+ k 1)))
           (loop while (> k 0) do
             (setq k (- k 1))
             (when (/= (h264-cab-bypass-local) 0)
               (setq mvd (wrap 32 (+ mvd (wrap 32 (ash (the u32 1) (logand k 31))))))))))
       (if (/= (h264-cab-bypass-local) 0) (h264-s32- (the s32 mvd)) (the s32 mvd)))))

(defun h264-cab-mvd (ctx-base amvd)
  "Decode signed mvd_lX component (ctx-base 40=x, 47=y) with neighbor |mvd| sum AMVD."
  (declare (type u32 ctx-base amvd))
  (h264-with-cabac (h264-cab-mvd-local ctx-base amvd)))

(defun h264-cab-qp-delta (last-nonzero)
  (declare (type u32 last-nonzero))
  (h264-with-cabac
    (when (= (h264-cab-bin-local (+ 60 last-nonzero)) 0)
      (return-from h264-cab-done 0))
    (let ((val 1) (ctx 2))
      (declare (type u32 val ctx))
      (loop while (and (< val 104) (/= (h264-cab-bin-local (+ 60 ctx)) 0)) do
        (setq ctx 3 val (+ val 1)))
      (if (/= (logand val 1) 0)
          (the s32 (ash (+ val 1) -1))
          (- (the s32 (ash val -1)))))))

(defun h264-cab-intra-chroma-mode (cond-a cond-b)
  (declare (type u32 cond-a cond-b))
  (h264-with-cabac
    (when (= (h264-cab-bin-local (+ 64 cond-a cond-b)) 0) (return-from h264-cab-done 0))
    (when (= (h264-cab-bin-local 67) 0) (return-from h264-cab-done 1))
    (if (= (h264-cab-bin-local 67) 0) 2 3)))

(defun h264-cab-cbp (left-cbp top-cbp)
  "Decode CABAC coded_block_pattern (luma bits 0..3, chroma bits 4..5)."
  (declare (type u32 left-cbp top-cbp))
  (h264-with-cabac
    (let ((cbp 0))
      (declare (type u32 cbp))
      ;; Luma 4 bits (ctx 73..76)
      (let ((c0 (+ (if (= (logand left-cbp 2) 0) 1 0) (if (= (logand top-cbp 4) 0) 2 0))))
        (declare (type u32 c0))
        (setq cbp (h264-cab-bin-local (+ 73 c0))))
      (let ((c1 (+ (if (= (logand cbp 1) 0) 1 0) (if (= (logand top-cbp 8) 0) 2 0))))
        (declare (type u32 c1))
        (setq cbp (logior cbp (ash (h264-cab-bin-local (+ 73 c1)) 1))))
      (let ((c2 (+ (if (= (logand left-cbp 8) 0) 1 0) (if (= (logand cbp 1) 0) 2 0))))
        (declare (type u32 c2))
        (setq cbp (logior cbp (ash (h264-cab-bin-local (+ 73 c2)) 2))))
      (let ((c3 (+ (if (= (logand cbp 4) 0) 1 0) (if (= (logand cbp 2) 0) 2 0))))
        (declare (type u32 c3))
        (setq cbp (logior cbp (ash (h264-cab-bin-local (+ 73 c3)) 3))))
      ;; Chroma 0..2 (ctx 77..84)
      (let* ((ca (logand (ash left-cbp -4) 3))
             (cb (logand (ash top-cbp -4) 3))
             (cc0 (+ (if (> ca 0) 1 0) (if (> cb 0) 2 0))))
        (declare (type u32 ca cb cc0))
        (when (/= (h264-cab-bin-local (+ 77 cc0)) 0)
          (let* ((cc1 (+ 4 (if (= ca 2) 1 0) (if (= cb 2) 2 0)))
                 (chr (+ 1 (h264-cab-bin-local (+ 77 cc1)))))
            (declare (type u32 cc1 chr))
            (setq cbp (logior cbp (ash chr 4))))))
      cbp)))

(declaim (type (simple-array (unsigned-byte 8) (64)) *h264-cab-sig-idx*)
         (type (simple-array (unsigned-byte 16) (8)) *h264-cab-cbf-base* *h264-cab-sig-base*
               *h264-cab-last-base* *h264-cab-lvl-base*))

(defparameter *h264-cab-sig-idx* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
;; Block categories 0..5: 0=LumaDC16, 1=LumaAC16, 2=Luma4x4, 3=ChromaDC, 4=ChromaAC, 5=Luma8x8
(defparameter *h264-cab-cbf-base*  (make-array 8 :element-type '(unsigned-byte 16) :initial-contents '(85 89 93 97 101 0 0 0)))
(defparameter *h264-cab-sig-base*  (make-array 8 :element-type '(unsigned-byte 16) :initial-contents '(105 120 134 149 152 402 0 0)))
(defparameter *h264-cab-last-base* (make-array 8 :element-type '(unsigned-byte 16) :initial-contents '(166 181 195 210 213 417 0 0)))
(defparameter *h264-cab-lvl-base*  (make-array 8 :element-type '(unsigned-byte 16) :initial-contents '(227 237 247 257 266 426 0 0)))

(defmacro h264-cab-residual-local (cat cbf-inc max-coeff start-idx out-coeffs)
  "Register-hoisted CABAC residual decode (CAT 0..4) inside H264-WITH-CABAC -> count of non-zero coeffs."
  `(block h264-res-done
     (let ((c7 (logand ,cat 7)))
       (declare (type u32 c7))
       (when (< c7 5)
         (when (= (h264-cab-bin-local (+ (aref *h264-cab-cbf-base* c7) ,cbf-inc)) 0)
           (return-from h264-res-done 0)))
       (let ((sig-base (aref *h264-cab-sig-base* c7))
             (last-base (aref *h264-cab-last-base* c7))
             (last-i (- ,max-coeff 1))
             (n-sig 0)
             (is-8x8 (= c7 5)))
         (declare (type u32 sig-base last-base last-i n-sig))
         (dotimes (i last-i)
           (let ((sctx (+ sig-base (if is-8x8 (aref *h264-cabac-sig8x8* (logand i 63)) i))))
             (declare (type u32 sctx))
             (when (/= (h264-cab-bin-local sctx) 0)
               (setf (aref *h264-cab-sig-idx* (logand n-sig 63)) (wrap 8 i))
               (setq n-sig (+ n-sig 1))
               (let ((lctx (+ last-base (if is-8x8 (aref *h264-cabac-last8x8* (logand i 63)) i))))
                 (declare (type u32 lctx))
                 (when (/= (h264-cab-bin-local lctx) 0)
                   (return)))))
           (when (= i (- last-i 1))
             (setf (aref *h264-cab-sig-idx* (logand n-sig 63)) (wrap 8 last-i))
             (setq n-sig (+ n-sig 1))))
         (when (= n-sig 0)
           (setf (aref *h264-cab-sig-idx* 0) (wrap 8 last-i))
           (setq n-sig 1))
         (let ((lvl-base (aref *h264-cab-lvl-base* c7))
               (num-eq1 0)
               (num-gt1 0)
               (max-gt1-inc (if (= c7 3) 3 4)))
           (declare (type u32 lvl-base num-eq1 num-gt1 max-gt1-inc))
           (loop for k from (- n-sig 1) downto 0 do
             (let* ((c1 (if (/= num-gt1 0) 0 (if (< num-eq1 3) (+ num-eq1 1) 4)))
                    (abs-m1 0))
               (declare (type u32 c1 abs-m1))
               (when (/= (h264-cab-bin-local (+ lvl-base c1)) 0)
                 (setq abs-m1 1)
                 (let ((c2 (+ 5 (if (< num-gt1 max-gt1-inc) num-gt1 max-gt1-inc))))
                   (declare (type u32 c2))
                   (loop while (and (< abs-m1 14) (/= (h264-cab-bin-local (+ lvl-base c2)) 0)) do
                     (setq abs-m1 (+ abs-m1 1)))
                   (when (= abs-m1 14)
                     (let ((egk 0))
                       (declare (type u32 egk))
                       (loop while (and (< egk 24) (/= (h264-cab-bypass-local) 0)) do
                         (setq abs-m1 (wrap 32 (+ abs-m1 (wrap 32 (ash (the u32 1) (logand egk 31)))))
                               egk (+ egk 1)))
                       (loop while (> egk 0) do
                         (setq egk (- egk 1))
                         (when (/= (h264-cab-bypass-local) 0)
                           (setq abs-m1 (wrap 32 (+ abs-m1 (wrap 32 (ash (the u32 1) (logand egk 31))))))))))))
               (let* ((sgn (h264-cab-bypass-local))
                      (mag (+ abs-m1 1))
                      (lvl (if (/= sgn 0) (h264-s32- (the s32 mag)) (the s32 mag)))
                      (spos (+ ,start-idx (aref *h264-cab-sig-idx* (logand k 63)))))
                 (declare (type u32 sgn mag spos) (type s32 lvl))
                 (setf (aref ,out-coeffs spos) lvl)
                 (if (= mag 1)
                     (setq num-eq1 (+ num-eq1 1))
                     (setq num-gt1 (+ num-gt1 1)))))))
         n-sig))))

(defun h264-cab-residual (cat cbf-inc max-coeff start-idx out-coeffs)
  "Decode one CABAC residual block (CAT 0..5, [H264] 9.3.2.8 & 9.3.3.1.3) into OUT-COEFFS."
  (declare (type u32 cat cbf-inc max-coeff start-idx))
  (h264-with-cabac (h264-cab-residual-local cat cbf-inc max-coeff start-idx out-coeffs)))

;; Precomputed scan-order dequantization tables (power-of-two padded for zero bounds checks):
;;   *h264-dq4-val*[sl*1024 + qp*16 + k] = V4x4[qrem][rpos]*act_sl[sl][rpos] << (qdiv-4) for qp>=24,
;;                                         V4x4[qrem][rpos]*act_sl[sl][rpos] for qp<24 (sl in 0..5)
;;   *h264-dq8*[(sl-6)*384 + qrem*64 + k] = V8x8[qrem][rpos] * act_sl[sl][rpos] (sl in 6..7)
(declaim (type (simple-array (signed-byte 32) (8192)) *h264-dq4-val*)
         (type (simple-array (unsigned-byte 16) (1024)) *h264-dq8*)
         (type (simple-array (unsigned-byte 8) (64)) *h264-qp-div* *h264-qp-rem*)
         (type s32 *h264-last-dc*))

(defparameter *h264-dq4-val* (make-array 8192 :element-type '(signed-byte 32) :initial-element 160))
(defparameter *h264-dq8* (make-array 1024 :element-type '(unsigned-byte 16) :initial-element 320))
(defparameter *h264-qp-div*
  (make-array 64 :element-type '(unsigned-byte 8)
              :initial-contents '(0 0 0 0 0 0 1 1 1 1 1 1 2 2 2 2 2 2 3 3 3 3 3 3
                                  4 4 4 4 4 4 5 5 5 5 5 5 6 6 6 6 6 6 7 7 7 7 7 7
                                  8 8 8 8 8 8 8 8 8 8 8 8 8 8 8 8)))
(defparameter *h264-qp-rem*
  (make-array 64 :element-type '(unsigned-byte 8)
              :initial-contents '(0 1 2 3 4 5 0 1 2 3 4 5 0 1 2 3 4 5 0 1 2 3 4 5
                                  0 1 2 3 4 5 0 1 2 3 4 5 0 1 2 3 4 5 0 1 2 3 4 5
                                  0 1 2 3 4 5 0 0 0 0 0 0 0 0 0 0)))
(defparameter *h264-last-dc* 0)

(defmacro h264-dq4-scale-lo (lvl sc qdiv)
  "Constant-shift 4x4 dequantization for qdiv in 0..3 (qp < 24, zero kit_s128)."
  `(let ((p (sext 32 (wrap 32 (* ,lvl ,sc)))))
     (declare (type s32 p))
     (case ,qdiv
       (0 (ash (h264-s32+ p 8) -4))
       (1 (ash (h264-s32+ p 4) -3))
       (2 (ash (h264-s32+ p 2) -2))
       (t (ash (h264-s32+ p 1) -1)))))

(defmacro h264-dq8-scale (lvl sc qdiv)
  "Constant-shift 8x8 dequantization (zero kit_s128 / kit_sar) for qdiv in 0..8."
  `(let ((p (sext 32 (wrap 32 (* ,lvl ,sc)))))
     (declare (type s32 p))
     (case ,qdiv
       (0 (ash (h264-s32+ p 32) -6))
       (1 (ash (h264-s32+ p 16) -5))
       (2 (ash (h264-s32+ p 8) -4))
       (3 (ash (h264-s32+ p 4) -3))
       (4 (ash (h264-s32+ p 2) -2))
       (5 (ash (h264-s32+ p 1) -1))
       (6 p)
       (7 (sext 32 (wrap 32 (ash p 1))))
       (t (sext 32 (wrap 32 (ash p 2)))))))

(defmacro h264-cab-res-dq4-local (cat cbf-inc max-coeff start-idx qdiv dq-base out-raster)
  "Register-hoisted fused CABAC 4x4 residual decode + pre-shifted dequant inside H264-WITH-CABAC.
   Zero shift and zero multiply for |level|==1 when qp>=24; zero kit_u128."
  (let* ((is-const (integerp cat))
         (cbf-b  (if is-const (aref #(85 89 93 97 101 0 0 0) cat) `(aref *h264-cab-cbf-base* (logand ,cat 7))))
         (sig-b  (if is-const (aref #(105 120 134 149 152 402 0 0) cat) `(aref *h264-cab-sig-base* (logand ,cat 7))))
         (last-b (if is-const (aref #(166 181 195 210 213 417 0 0) cat) `(aref *h264-cab-last-base* (logand ,cat 7))))
         (lvl-b  (if is-const (aref #(227 237 247 257 266 426 0 0) cat) `(aref *h264-cab-lvl-base* (logand ,cat 7))))
         (can-dc (not (and (integerp start-idx) (/= start-idx 0)))))
    `(block h264-dq4-done
       (when (= (h264-cab-bin-local (+ ,cbf-b ,cbf-inc)) 0)
         (return-from h264-dq4-done 0))
       (let ((last-i (- ,max-coeff 1))
             (n-sig 0)
             (got-last 0))
         (declare (type u32 last-i n-sig got-last))
         (dotimes (i last-i)
           (when (/= (h264-cab-bin-local (+ ,sig-b i)) 0)
             (setf (aref *h264-cab-sig-idx* (logand n-sig 63)) (wrap 8 i))
             (setq n-sig (+ n-sig 1))
             (when (/= (h264-cab-bin-local (+ ,last-b i)) 0)
               (setq got-last 1)
               (return))))
         (when (= got-last 0)
           (setf (aref *h264-cab-sig-idx* (logand n-sig 63)) (wrap 8 last-i))
           (setq n-sig (+ n-sig 1)))
         (let* (,@(when can-dc `((dc-only (and (= ,start-idx 0) (= n-sig 1) (= (aref *h264-cab-sig-idx* 0) 0)))))
                (num-eq1 0)
                (num-gt1 0))
           (declare (type u32 num-eq1 num-gt1))
           ,(if can-dc
                `(unless dc-only
                   (dotimes (k 16)
                     (declare (independent))
                     (setf (aref ,out-raster k) 0)))
                `(dotimes (k 16)
                   (declare (independent))
                   (setf (aref ,out-raster k) 0)))
           (loop for k from (- n-sig 1) downto 0 do
             (let* ((c1 (if (/= num-gt1 0) 0 (if (< num-eq1 3) (+ num-eq1 1) 4)))
                    (abs-m1 0))
               (declare (type u32 c1 abs-m1))
               (when (/= (h264-cab-bin-local (+ ,lvl-b c1)) 0)
                 (setq abs-m1 1)
                 (let ((c2 (+ 5 (if (< num-gt1 4) num-gt1 4))))
                   (declare (type u32 c2))
                   (loop while (and (< abs-m1 14) (/= (h264-cab-bin-local (+ ,lvl-b c2)) 0)) do
                     (setq abs-m1 (+ abs-m1 1)))
                   (when (= abs-m1 14)
                     (let ((egk 0))
                       (declare (type u32 egk))
                       (loop while (and (< egk 24) (/= (h264-cab-bypass-local) 0)) do
                         (setq abs-m1 (wrap 32 (+ abs-m1 (wrap 32 (ash (the u32 1) (logand egk 31)))))
                               egk (+ egk 1)))
                       (loop while (> egk 0) do
                         (setq egk (- egk 1))
                         (when (/= (h264-cab-bypass-local) 0)
                           (setq abs-m1 (wrap 32 (+ abs-m1 (wrap 32 (ash (the u32 1) (logand egk 31))))))))))))
               (let* ((sgn (h264-cab-bypass-local))
                      (spos (logand (+ ,start-idx (aref *h264-cab-sig-idx* (logand k 63))) 15))
                      (sc (aref *h264-dq4-val* (logand (+ ,dq-base spos) #x1FFF)))
                      (dq (if (= abs-m1 0)
                              (if (>= ,qdiv 4)
                                  (if (/= sgn 0) (h264-s32- sc) sc)
                                  (h264-dq4-scale-lo (if (/= sgn 0) -1 1) sc ,qdiv))
                              (let* ((mag (+ abs-m1 1))
                                     (lvl (if (/= sgn 0) (h264-s32- (the s32 mag)) (the s32 mag))))
                                (declare (type u32 mag) (type s32 lvl))
                                (if (>= ,qdiv 4)
                                    (sext 32 (wrap 32 (* lvl sc)))
                                    (h264-dq4-scale-lo lvl sc ,qdiv))))))
                 (declare (type u32 sgn spos) (type s32 sc dq))
                 ,(if can-dc
                      `(if dc-only
                           (setq *h264-last-dc* dq)
                           (setf (aref ,out-raster (logand (aref *h264-zigzag-4x4* spos) 15)) dq))
                      `(setf (aref ,out-raster (logand (aref *h264-zigzag-4x4* spos) 15)) dq))
                 (if (= abs-m1 0)
                     (setq num-eq1 (+ num-eq1 1))
                     (setq num-gt1 (+ num-gt1 1))))))
           ,(if can-dc `(if dc-only -1 (the s32 n-sig)) `(the s32 n-sig)))))))

(defmacro h264-cab-res-dq8-local (qdiv dq-base out-raster)
  "Register-hoisted fused CABAC 8x8 residual decode + dequant inside H264-WITH-CABAC -> n-sig."
  `(let ((n-sig 0)
         (got-last 0))
     (declare (type u32 n-sig got-last))
     (dotimes (i 63)
       (when (/= (h264-cab-bin-local (+ 402 (aref *h264-cabac-sig8x8* (logand i 63)))) 0)
         (setf (aref *h264-cab-sig-idx* (logand n-sig 63)) (wrap 8 i))
         (setq n-sig (+ n-sig 1))
         (when (/= (h264-cab-bin-local (+ 417 (aref *h264-cabac-last8x8* (logand i 63)))) 0)
           (setq got-last 1)
           (return))))
     (when (= got-last 0)
       (setf (aref *h264-cab-sig-idx* (logand n-sig 63)) 63)
       (setq n-sig (+ n-sig 1)))
     (dotimes (k 64)
       (declare (independent))
       (setf (aref ,out-raster k) 0))
     (let ((num-eq1 0)
           (num-gt1 0))
       (declare (type u32 num-eq1 num-gt1))
       (loop for k from (- n-sig 1) downto 0 do
         (let* ((c1 (if (/= num-gt1 0) 0 (if (< num-eq1 3) (+ num-eq1 1) 4)))
                (abs-m1 0))
           (declare (type u32 c1 abs-m1))
           (when (/= (h264-cab-bin-local (+ 426 c1)) 0)
             (setq abs-m1 1)
             (let ((c2 (+ 5 (if (< num-gt1 4) num-gt1 4))))
               (declare (type u32 c2))
               (loop while (and (< abs-m1 14) (/= (h264-cab-bin-local (+ 426 c2)) 0)) do
                 (setq abs-m1 (+ abs-m1 1)))
               (when (= abs-m1 14)
                 (let ((egk 0))
                   (declare (type u32 egk))
                   (loop while (and (< egk 24) (/= (h264-cab-bypass-local) 0)) do
                     (setq abs-m1 (wrap 32 (+ abs-m1 (wrap 32 (ash (the u32 1) (logand egk 31)))))
                           egk (+ egk 1)))
                   (loop while (> egk 0) do
                     (setq egk (- egk 1))
                     (when (/= (h264-cab-bypass-local) 0)
                       (setq abs-m1 (wrap 32 (+ abs-m1 (wrap 32 (ash (the u32 1) (logand egk 31))))))))))))
           (let* ((sgn (h264-cab-bypass-local))
                  (mag (+ abs-m1 1))
                  (lvl (if (/= sgn 0) (h264-s32- (the s32 mag)) (the s32 mag)))
                  (spos (logand (aref *h264-cab-sig-idx* (logand k 63)) 63))
                  (sc (the s32 (aref *h264-dq8* (logand (+ ,dq-base spos) 1023))))
                  (dq (h264-dq8-scale lvl sc ,qdiv)))
             (declare (type u32 sgn mag spos) (type s32 lvl sc dq))
             (setf (aref ,out-raster (logand (aref *h264-zigzag-8x8* spos) 63)) dq)
             (if (= abs-m1 0)
                 (setq num-eq1 (+ num-eq1 1))
                 (setq num-gt1 (+ num-gt1 1)))))))
     n-sig))

(defun h264-cab-res-dq4 (cat cbf-inc max-coeff start-idx qp sl-idx out-raster)
  "Fused CABAC 4x4 residual decode + scan-order dequant into raster OUT-RASTER[0..15]."
  (declare (type u32 cat cbf-inc max-coeff start-idx qp sl-idx)
           (type (simple-array (signed-byte 32) (16)) out-raster))
  (let* ((qp6 (logand qp 63))
         (qdiv (the u32 (aref *h264-qp-div* qp6)))
         (dq-base (+ (ash sl-idx 10) (ash qp6 4))))
    (declare (type u32 qp6 qdiv dq-base))
    (h264-with-cabac
      (h264-cab-res-dq4-local cat cbf-inc max-coeff start-idx qdiv dq-base out-raster))))

(defun h264-cab-res-dq8 (qp sl-idx out-raster)
  "Fused CABAC 8x8 residual decode + scan-order dequant into raster OUT-RASTER[0..63] -> n-sig."
  (declare (type u32 qp sl-idx)
           (type (simple-array (signed-byte 32) (64)) out-raster))
  (let* ((qp6 (logand qp 63))
         (qdiv (the u32 (aref *h264-qp-div* qp6)))
         (qrem (the u32 (aref *h264-qp-rem* qp6)))
         (dq-base (+ (* (- sl-idx 6) 384) (* qrem 64))))
    (declare (type u32 qp6 qdiv qrem dq-base))
    (h264-with-cabac
      (h264-cab-res-dq8-local qdiv dq-base out-raster))))
