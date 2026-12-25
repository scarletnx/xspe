;;;; tape3420.lisp - IBM 2400 / 3420 / 3480 / 3490 channel-attached magnetic tape control unit and drives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (Ibm360/ibm360_mt.c), [S370POP] chapter 12-13, and
;;;; IBM 3803/3420 Component Description (GA32-0020) / IBM 3480 Subsystem
;;;; Reference (GA32-0042) *(unverified: details from memory and SIMH)*.
;;;;
;;;; Supports 8 tape units with:
;;;;   - SIMH .tap framing: 4-byte LE leading length, payload padded to even
;;;;     length, 4-byte LE trailing length; 0 = tape mark, #xFFFFFFFF = EOM.
;;;;   - AWS / HET framing: 6-byte header (u16 LE cur-len, u16 LE prev-len,
;;;;     flags1 (#x80 BOR, #x40 TM, #x20 EOR), flags2); compressed HET blocks
;;;;     are refused once via DEV-REFUSE.
;;;;   - 24-byte 3420/3480 sense buffer per unit.

(in-package :dev.storage.tape3420)

(defconstant +tape3420-units+ 8)
(defconstant +tape3420-buf-size+ 65536)
(defconstant +tape3420-img-size+ 65536)
(defconstant +tape3420-unit-cap+ 8192)

;; Tape image formats
(defconstant +tape3420-fmt-simh+ 0)
(defconstant +tape3420-fmt-aws+ 1)

;; Drive models
(defconstant +tape3420-model-2400+ 0)
(defconstant +tape3420-model-3420+ 1)
(defconstant +tape3420-model-3480+ 2)
(defconstant +tape3420-model-3490+ 3)

;; CCW opcodes
(defconstant +ccw-write+ #x01)
(defconstant +ccw-read+ #x02)
(defconstant +ccw-nop+ #x03)
(defconstant +ccw-sense+ #x04)
(defconstant +ccw-rewind+ #x07)
(defconstant +ccw-read-bwd+ #x0C)
(defconstant +ccw-run+ #x0F)            ; Rewind and Unload
(defconstant +ccw-erg+ #x17)            ; Erase Gap
(defconstant +ccw-wtm+ #x1F)            ; Write Tape Mark
(defconstant +ccw-bsb+ #x27)            ; Backspace Block
(defconstant +ccw-bsf+ #x2F)            ; Backspace File
(defconstant +ccw-fsb+ #x37)            ; Forward Space Block
(defconstant +ccw-fsf+ #x3F)            ; Forward Space File
(defconstant +ccw-sense-id+ #xE4)
(defconstant +ccw-mode-800+ #xCB)       ; 800 bpi NRZI
(defconstant +ccw-mode-1600+ #xC3)      ; 1600 bpi PE
(defconstant +ccw-mode-6250+ #xD3)      ; 6250 bpi GCR

;; S/360-370 Unit Status bits ([S370POP] 12-48)
(defconstant +us-attn+ #x80)
(defconstant +us-sm+ #x40)
(defconstant +us-cue+ #x20)
(defconstant +us-busy+ #x10)
(defconstant +us-ce+ #x08)
(defconstant +us-de+ #x04)
(defconstant +us-uc+ #x02)
(defconstant +us-ux+ #x01)

;; Sense byte 0 bits (IBM 3803/3420)
(defconstant +s0-cmd-rej+ #x80)
(defconstant +s0-int-req+ #x40)
(defconstant +s0-bus-out+ #x20)
(defconstant +s0-eq-chk+ #x10)
(defconstant +s0-data-chk+ #x08)
(defconstant +s0-overrun+ #x04)
(defconstant +s0-wc-zero+ #x02)
(defconstant +s0-data-conv+ #x01)

;; Sense byte 1 bits
(defconstant +s1-noise+ #x80)
(defconstant +s1-tu-a+ #x40)            ; Tape Unit Status A (ready/rewinding)
(defconstant +s1-tu-b+ #x20)            ; Tape Unit Status B (not ready)
(defconstant +s1-7trk+ #x10)
(defconstant +s1-load-pt+ #x08)         ; At BOT (load point)
(defconstant +s1-wr-stat+ #x04)         ; Last operation was write
(defconstant +s1-file-prot+ #x02)       ; File protect (no write ring)
(defconstant +s1-not-cap+ #x01)

;; AWS/HET header flags1 bits
(defconstant +aws-bor+ #x80)
(defconstant +aws-tm+ #x40)
(defconstant +aws-eor+ #x20)
(defconstant +aws-het-comp+ #x03)       ; ZLIB (1) or BZIP2 (2) compressed

;; Refusal bits
(defconstant +rf-het-comp+ 0)
(defconstant +rf-unknown-ccw+ 1)

(defmacro t3420-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (tape3420 (:include dev))
  ;; Declared register backing slots
  (unit 0 :type u32)
  (cmd 0 :type u32)
  (count 0 :type u32)
  (addr 0 :type u32)
  (mode #xC3 :type u32)
  (sense-idx 0 :type u32)
  (ctrl 0 :type u32)                    ; bit 0: IRQ enable, bit 1: DMA enable
  (buf-idx 0 :type u32)
  ;; Per-unit state (8 drives)
  (online (t3420-arr u8 8 0) :type (simple-array u8 (8)))
  (wring (t3420-arr u8 8 1) :type (simple-array u8 (8)))
  (fmt (t3420-arr u8 8 0) :type (simple-array u8 (8)))
  (model (t3420-arr u8 8 1) :type (simple-array u8 (8)))
  (ustatus (t3420-arr u8 8 0) :type (simple-array u8 (8)))
  (umode (t3420-arr u8 8 #xC3) :type (simple-array u8 (8)))
  (upos (t3420-arr u32 8 0) :type (simple-array u32 (8)))
  (ulen (t3420-arr u32 8 0) :type (simple-array u32 (8)))
  (ufile (t3420-arr u32 8 0) :type (simple-array u32 (8)))
  (urec (t3420-arr u32 8 0) :type (simple-array u32 (8)))
  (uprev (t3420-arr u32 8 0) :type (simple-array u32 (8)))
  (udelay (t3420-arr u32 8 0) :type (simple-array u32 (8)))
  (uwrite-last (t3420-arr u8 8 0) :type (simple-array u8 (8)))
  ;; 24-byte sense block per unit (8 * 24 = 192)
  (sense (t3420-arr u8 192 0) :type (simple-array u8 (192)))
  ;; Last CCW transfer count / residual
  (last-xfer 0 :type u32)
  (residual 0 :type u32)
  ;; Transfer staging buffer (64 KiB) and per-unit image storage (8 x 8 KiB)
  (buf (t3420-arr u8 65536 0) :type (simple-array u8 (65536)))
  (img (t3420-arr u8 65536 0) :type (simple-array u8 (65536))))

(defun t3420-u (d)
  (declare (type tape3420 d))
  (logand (tape3420-unit d) 7))

(defun t3420-img-base (u)
  (declare (type u32 u))
  (* (logand u 7) +tape3420-unit-cap+))

(defun t3420-img-r8 (d u off)
  (declare (type tape3420 d) (type u32 u off))
  (if (< off +tape3420-unit-cap+)
      (aref (tape3420-img d) (+ (t3420-img-base u) off))
      0))

(defun t3420-img-w8 (d u off v)
  (declare (type tape3420 d) (type u32 u off v))
  (when (< off +tape3420-unit-cap+)
    (setf (aref (tape3420-img d) (+ (t3420-img-base u) off)) (wrap 8 v)))
  nil)

(defun t3420-img-r16le (d u off)
  (declare (type tape3420 d) (type u32 u off))
  (logior (t3420-img-r8 d u off)
          (ash (t3420-img-r8 d u (+ off 1)) 8)))

(defun t3420-img-w16le (d u off v)
  (declare (type tape3420 d) (type u32 u off v))
  (t3420-img-w8 d u off (logand v #xFF))
  (t3420-img-w8 d u (+ off 1) (logand (ash v -8) #xFF))
  nil)

(defun t3420-img-r32le (d u off)
  (declare (type tape3420 d) (type u32 u off))
  (logior (t3420-img-r8 d u off)
          (ash (t3420-img-r8 d u (+ off 1)) 8)
          (ash (t3420-img-r8 d u (+ off 2)) 16)
          (ash (t3420-img-r8 d u (+ off 3)) 24)))

(defun t3420-img-w32le (d u off v)
  (declare (type tape3420 d) (type u32 u off v))
  (t3420-img-w8 d u off (logand v #xFF))
  (t3420-img-w8 d u (+ off 1) (logand (ash v -8) #xFF))
  (t3420-img-w8 d u (+ off 2) (logand (ash v -16) #xFF))
  (t3420-img-w8 d u (+ off 3) (logand (ash v -24) #xFF))
  nil)

(defun t3420-build-sense (d u s0)
  "Populate the 24-byte sense block for unit U with sense byte 0 = S0."
  (declare (type tape3420 d) (type u32 u s0))
  (let* ((u7 (logand u 7))
         (base (* u7 24))
         (on (aref (tape3420-online d) u7))
         (wr (aref (tape3420-wring d) u7))
         (pos (aref (tape3420-upos d) u7))
         (mdl (aref (tape3420-model d) u7))
         (s1 (logior (if (/= on 0) +s1-tu-a+ +s1-tu-b+)
                     (if (= pos 0) +s1-load-pt+ 0)
                     (if (/= (aref (tape3420-uwrite-last d) u7) 0) +s1-wr-stat+ 0)
                     (if (= wr 0) +s1-file-prot+ 0))))
    (declare (type u32 u7 base on wr pos mdl s1))
    (dotimes (i 24)
      (setf (aref (tape3420-sense d) (+ base i)) 0))
    (setf (aref (tape3420-sense d) base) (wrap 8 s0)
          (aref (tape3420-sense d) (+ base 1)) (wrap 8 s1)
          ;; Byte 3: 3420/3803 format/density indicators; byte 6: model code
          (aref (tape3420-sense d) (+ base 3)) (if (= (aref (tape3420-umode d) u7) +ccw-mode-6250+) #x04 #x00)
          (aref (tape3420-sense d) (+ base 6)) (cond ((= mdl +tape3420-model-3480+) #x80)
                                                     ((= mdl +tape3420-model-3490+) #x90)
                                                     ((= mdl +tape3420-model-2400+) #x24)
                                                     (t #x23))
          (aref (tape3420-sense d) (+ base 9)) (wrap 8 u7)))
  nil)

(defun tape3420-sense-byte (d u idx)
  (declare (type tape3420 d) (type u32 u idx))
  (if (< idx 24)
      (aref (tape3420-sense d) (+ (* (logand u 7) 24) idx))
      0))

(defun tape3420-mount (d u byte-len wring)
  "Mount an image of BYTE-LEN bytes (already placed in image storage) on unit U."
  (declare (type tape3420 d) (type u32 u byte-len wring))
  (let ((u7 (logand u 7))
        (clamped (min byte-len +tape3420-unit-cap+)))
    (declare (type u32 u7 clamped))
    (setf (aref (tape3420-online d) u7) 1
          (aref (tape3420-wring d) u7) (if (/= wring 0) 1 0)
          (aref (tape3420-ulen d) u7) clamped
          (aref (tape3420-upos d) u7) 0
          (aref (tape3420-ufile d) u7) 0
          (aref (tape3420-urec d) u7) 0
          (aref (tape3420-uprev d) u7) 0
          (aref (tape3420-uwrite-last d) u7) 0)
    (t3420-build-sense d u7 0))
  nil)

(defun tape3420-unmount (d u)
  (declare (type tape3420 d) (type u32 u))
  (let ((u7 (logand u 7)))
    (declare (type u32 u7))
    (setf (aref (tape3420-online d) u7) 0
          (aref (tape3420-upos d) u7) 0
          (aref (tape3420-ufile d) u7) 0
          (aref (tape3420-urec d) u7) 0)
    (t3420-build-sense d u7 +s0-int-req+))
  nil)

(defun tape3420-set-write-ring (d u wring)
  (declare (type tape3420 d) (type u32 u wring))
  (let ((u7 (logand u 7)))
    (declare (type u32 u7))
    (setf (aref (tape3420-wring d) u7) (if (/= wring 0) 1 0))
    (t3420-build-sense d u7 0))
  nil)

(defun tape3420-set-format (d u fmt)
  (declare (type tape3420 d) (type u32 u fmt))
  (setf (aref (tape3420-fmt d) (logand u 7)) (if (= fmt +tape3420-fmt-aws+) +tape3420-fmt-aws+ +tape3420-fmt-simh+))
  nil)

(defun tape3420-set-model (d u model)
  (declare (type tape3420 d) (type u32 u model))
  (setf (aref (tape3420-model d) (logand u 7)) (logand model 3))
  nil)

(defun tape3420-buf-get (d idx)
  (declare (type tape3420 d) (type u32 idx))
  (aref (tape3420-buf d) (logand idx #xFFFF)))

(defun tape3420-buf-set (d idx v)
  (declare (type tape3420 d) (type u32 idx v))
  (setf (aref (tape3420-buf d) (logand idx #xFFFF)) (wrap 8 v))
  nil)

(defun tape3420-image-get (d u off)
  (declare (type tape3420 d) (type u32 u off))
  (t3420-img-r8 d u off))

(defun tape3420-image-set (d u off v)
  (declare (type tape3420 d) (type u32 u off v))
  (t3420-img-w8 d u off v))

(defun tape3420-image-len (d u)
  (declare (type tape3420 d) (type u32 u))
  (aref (tape3420-ulen d) (logand u 7)))

(defun tape3420-unit-pos (d u)
  (declare (type tape3420 d) (type u32 u))
  (aref (tape3420-upos d) (logand u 7)))

(defun tape3420-unit-file (d u)
  (declare (type tape3420 d) (type u32 u))
  (aref (tape3420-ufile d) (logand u 7)))

(defun tape3420-unit-rec (d u)
  (declare (type tape3420 d) (type u32 u))
  (aref (tape3420-urec d) (logand u 7)))

;;; ---- SIMH .tap and AWS/HET record framing ---------------------------------

(defun t3420-pad2 (n)
  (declare (type u32 n))
  (logand (+ n 1) #xFFFFFFFE))

(defun t3420-read-fwd-record (d u max-count)
  "Read one forward record into BUF. Returns status byte: CE|DE ok, CE|DE|UX on tape mark/EOM, CE|DE|UC on error."
  (declare (type tape3420 d) (type u32 u max-count))
  (let* ((pos (aref (tape3420-upos d) u))
         (len (aref (tape3420-ulen d) u))
         (fmt (aref (tape3420-fmt d) u)))
    (declare (type u32 pos len fmt))
    (setf (tape3420-last-xfer d) 0
          (tape3420-residual d) max-count)
    (cond
      ((= fmt +tape3420-fmt-simh+)
       (if (> (+ pos 4) len)
           (progn (t3420-build-sense d u 0)
                  (logior +us-ce+ +us-de+ +us-ux+))
           (let ((hdr (t3420-img-r32le d u pos)))
             (declare (type u32 hdr))
             (cond
               ((= hdr 0)
                ;; Tape mark
                (setf (aref (tape3420-upos d) u) (+ pos 4)
                      (aref (tape3420-ufile d) u) (+ (aref (tape3420-ufile d) u) 1)
                      (aref (tape3420-urec d) u) 0)
                (t3420-build-sense d u 0)
                (logior +us-ce+ +us-de+ +us-ux+))
               ((= hdr #xFFFFFFFF)
                ;; End of medium
                (t3420-build-sense d u 0)
                (logior +us-ce+ +us-de+ +us-ux+))
               (t
                (let* ((err-flag (logbitp 31 hdr))
                       (rlen (logand hdr #x00FFFFFF))
                       (padded (t3420-pad2 rlen))
                       (next-pos (+ pos 4 padded 4)))
                  (declare (type u32 rlen padded next-pos))
                  (if (> next-pos len)
                      (progn (t3420-build-sense d u +s0-data-chk+)
                             (logior +us-ce+ +us-de+ +us-uc+))
                      (let ((take (min rlen (min max-count +tape3420-buf-size+))))
                        (declare (type u32 take))
                        (dotimes (i take)
                          (setf (aref (tape3420-buf d) i) (t3420-img-r8 d u (+ pos 4 i))))
                        (setf (aref (tape3420-upos d) u) next-pos
                              (aref (tape3420-urec d) u) (+ (aref (tape3420-urec d) u) 1)
                              (aref (tape3420-uprev d) u) rlen
                              (tape3420-last-xfer d) take
                              (tape3420-residual d) (if (> max-count take) (- max-count take) 0))
                        (if err-flag
                            (progn (t3420-build-sense d u +s0-data-chk+)
                                   (logior +us-ce+ +us-de+ +us-uc+))
                            (progn (t3420-build-sense d u 0)
                                   (logior +us-ce+ +us-de+)))))))))))
      ;; AWS / HET format
      (t
       (if (> (+ pos 6) len)
           (progn (t3420-build-sense d u 0)
                  (logior +us-ce+ +us-de+ +us-ux+))
           (let ((clen (t3420-img-r16le d u pos))
                 (f1 (t3420-img-r8 d u (+ pos 4))))
             (declare (type u32 clen f1))
             (cond
               ((/= (logand f1 +aws-het-comp+) 0)
                (dev-refuse d +rf-het-comp+ "tape3420: compressed HET block flags=" (hex f1 2))
                (t3420-build-sense d u +s0-data-chk+)
                (logior +us-ce+ +us-de+ +us-uc+))
               ((/= (logand f1 +aws-tm+) 0)
                (setf (aref (tape3420-upos d) u) (+ pos 6)
                      (aref (tape3420-ufile d) u) (+ (aref (tape3420-ufile d) u) 1)
                      (aref (tape3420-urec d) u) 0
                      (aref (tape3420-uprev d) u) 0)
                (t3420-build-sense d u 0)
                (logior +us-ce+ +us-de+ +us-ux+))
               ((> (+ pos 6 clen) len)
                (t3420-build-sense d u +s0-data-chk+)
                (logior +us-ce+ +us-de+ +us-uc+))
               (t
                (let ((take (min clen (min max-count +tape3420-buf-size+))))
                  (declare (type u32 take))
                  (dotimes (i take)
                    (setf (aref (tape3420-buf d) i) (t3420-img-r8 d u (+ pos 6 i))))
                  (setf (aref (tape3420-upos d) u) (+ pos 6 clen)
                        (aref (tape3420-urec d) u) (+ (aref (tape3420-urec d) u) 1)
                        (aref (tape3420-uprev d) u) clen
                        (tape3420-last-xfer d) take
                        (tape3420-residual d) (if (> max-count take) (- max-count take) 0))
                  (t3420-build-sense d u 0)
                  (logior +us-ce+ +us-de+))))))))))

(defun t3420-bwd-step (d u read-into-buf max-count)
  "Step backward one block/TM. If READ-INTO-BUF /= 0, copy bytes in reverse into BUF (IBM Read Backward)."
  (declare (type tape3420 d) (type u32 u read-into-buf max-count))
  (let ((pos (aref (tape3420-upos d) u))
        (fmt (aref (tape3420-fmt d) u)))
    (declare (type u32 pos fmt))
    (setf (tape3420-last-xfer d) 0
          (tape3420-residual d) max-count)
    (if (= pos 0)
        (progn (t3420-build-sense d u 0)
               (logior +us-ce+ +us-de+ +us-uc+))
        (cond
          ((= fmt +tape3420-fmt-simh+)
           (if (< pos 4)
               (progn (setf (aref (tape3420-upos d) u) 0)
                      (t3420-build-sense d u +s0-data-chk+)
                      (logior +us-ce+ +us-de+ +us-uc+))
               (let ((trl (t3420-img-r32le d u (- pos 4))))
                 (declare (type u32 trl))
                 (if (= trl 0)
                     (progn
                       (setf (aref (tape3420-upos d) u) (- pos 4))
                       (when (> (aref (tape3420-ufile d) u) 0)
                         (setf (aref (tape3420-ufile d) u) (- (aref (tape3420-ufile d) u) 1)))
                       (t3420-build-sense d u 0)
                       (logior +us-ce+ +us-de+ +us-ux+))
                     (let* ((rlen (logand trl #x00FFFFFF))
                            (padded (t3420-pad2 rlen))
                            (need (+ padded 8)))
                       (declare (type u32 rlen padded need))
                       (if (< pos need)
                           (progn (setf (aref (tape3420-upos d) u) 0)
                                  (t3420-build-sense d u +s0-data-chk+)
                                  (logior +us-ce+ +us-de+ +us-uc+))
                           (let ((rec-start (- pos need)))
                             (declare (type u32 rec-start))
                             (when (/= read-into-buf 0)
                               (let ((take (min rlen (min max-count +tape3420-buf-size+))))
                                 (declare (type u32 take))
                                 ;; Read Backward places last byte of tape block first in buffer
                                 (dotimes (i take)
                                   (setf (aref (tape3420-buf d) i)
                                         (t3420-img-r8 d u (+ rec-start 4 (- rlen 1 i)))))
                                 (setf (tape3420-last-xfer d) take
                                       (tape3420-residual d) (if (> max-count take) (- max-count take) 0))))
                             (setf (aref (tape3420-upos d) u) rec-start)
                             (when (> (aref (tape3420-urec d) u) 0)
                               (setf (aref (tape3420-urec d) u) (- (aref (tape3420-urec d) u) 1)))
                             (t3420-build-sense d u 0)
                             (logior +us-ce+ +us-de+))))))))
          ;; AWS / HET backward using stored prev-len in next header or uprev
          (t
           (let* ((plen (if (< (+ pos 4) (aref (tape3420-ulen d) u))
                            (t3420-img-r16le d u (+ pos 2))
                            (aref (tape3420-uprev d) u)))
                  (need (+ 6 plen)))
             (declare (type u32 plen need))
             (if (< pos need)
                 (progn (setf (aref (tape3420-upos d) u) 0)
                        (t3420-build-sense d u 0)
                        (logior +us-ce+ +us-de+ +us-uc+))
                 (let* ((rec-start (- pos need))
                        (f1 (t3420-img-r8 d u (+ rec-start 4))))
                   (declare (type u32 rec-start f1))
                   (setf (aref (tape3420-upos d) u) rec-start
                         (aref (tape3420-uprev d) u) (t3420-img-r16le d u (+ rec-start 2)))
                   (if (/= (logand f1 +aws-tm+) 0)
                       (progn
                         (when (> (aref (tape3420-ufile d) u) 0)
                           (setf (aref (tape3420-ufile d) u) (- (aref (tape3420-ufile d) u) 1)))
                         (t3420-build-sense d u 0)
                         (logior +us-ce+ +us-de+ +us-ux+))
                       (progn
                         (when (/= read-into-buf 0)
                           (let ((take (min plen (min max-count +tape3420-buf-size+))))
                             (declare (type u32 take))
                             (dotimes (i take)
                               (setf (aref (tape3420-buf d) i)
                                     (t3420-img-r8 d u (+ rec-start 6 (- plen 1 i)))))
                             (setf (tape3420-last-xfer d) take
                                   (tape3420-residual d) (if (> max-count take) (- max-count take) 0))))
                         (when (> (aref (tape3420-urec d) u) 0)
                           (setf (aref (tape3420-urec d) u) (- (aref (tape3420-urec d) u) 1)))
                         (t3420-build-sense d u 0)
                         (logior +us-ce+ +us-de+)))))))))))

(defun t3420-write-record (d u count)
  "Write COUNT bytes from BUF as one tape record."
  (declare (type tape3420 d) (type u32 u count))
  (if (= (aref (tape3420-wring d) u) 0)
      (progn (t3420-build-sense d u +s0-cmd-rej+)
             (logior +us-ce+ +us-de+ +us-uc+))
      (let* ((pos (aref (tape3420-upos d) u))
             (fmt (aref (tape3420-fmt d) u))
             (cnt (min count +tape3420-buf-size+)))
        (declare (type u32 pos fmt cnt))
        (setf (aref (tape3420-uwrite-last d) u) 1)
        (cond
          ((= fmt +tape3420-fmt-simh+)
           (let* ((padded (t3420-pad2 cnt))
                  (end-pos (+ pos 4 padded 4)))
             (declare (type u32 padded end-pos))
             (if (> end-pos +tape3420-unit-cap+)
                 (progn (t3420-build-sense d u +s0-eq-chk+)
                        (logior +us-ce+ +us-de+ +us-ux+))
                 (progn
                   (t3420-img-w32le d u pos cnt)
                   (dotimes (i cnt)
                     (t3420-img-w8 d u (+ pos 4 i) (aref (tape3420-buf d) i)))
                   (when (> padded cnt)
                     (t3420-img-w8 d u (+ pos 4 cnt) 0))
                   (t3420-img-w32le d u (+ pos 4 padded) cnt)
                   (setf (aref (tape3420-upos d) u) end-pos
                         (aref (tape3420-ulen d) u) end-pos
                         (aref (tape3420-urec d) u) (+ (aref (tape3420-urec d) u) 1)
                         (aref (tape3420-uprev d) u) cnt
                         (tape3420-last-xfer d) cnt
                         (tape3420-residual d) 0)
                   (t3420-build-sense d u 0)
                   (logior +us-ce+ +us-de+)))))
          (t
           (let ((end-pos (+ pos 6 cnt)))
             (declare (type u32 end-pos))
             (if (> end-pos +tape3420-unit-cap+)
                 (progn (t3420-build-sense d u +s0-eq-chk+)
                        (logior +us-ce+ +us-de+ +us-ux+))
                 (progn
                   (t3420-img-w16le d u pos cnt)
                   (t3420-img-w16le d u (+ pos 2) (aref (tape3420-uprev d) u))
                   (t3420-img-w8 d u (+ pos 4) (logior +aws-bor+ +aws-eor+))
                   (t3420-img-w8 d u (+ pos 5) 0)
                   (dotimes (i cnt)
                     (t3420-img-w8 d u (+ pos 6 i) (aref (tape3420-buf d) i)))
                   (setf (aref (tape3420-upos d) u) end-pos
                         (aref (tape3420-ulen d) u) end-pos
                         (aref (tape3420-urec d) u) (+ (aref (tape3420-urec d) u) 1)
                         (aref (tape3420-uprev d) u) cnt
                         (tape3420-last-xfer d) cnt
                         (tape3420-residual d) 0)
                   (t3420-build-sense d u 0)
                   (logior +us-ce+ +us-de+)))))))))

(defun t3420-write-tm (d u)
  "Write a tape mark (EOF) on unit U."
  (declare (type tape3420 d) (type u32 u))
  (if (= (aref (tape3420-wring d) u) 0)
      (progn (t3420-build-sense d u +s0-cmd-rej+)
             (logior +us-ce+ +us-de+ +us-uc+))
      (let ((pos (aref (tape3420-upos d) u))
            (fmt (aref (tape3420-fmt d) u)))
        (declare (type u32 pos fmt))
        (setf (aref (tape3420-uwrite-last d) u) 1)
        (if (= fmt +tape3420-fmt-simh+)
            (if (> (+ pos 4) +tape3420-unit-cap+)
                (logior +us-ce+ +us-de+ +us-ux+)
                (progn
                  (t3420-img-w32le d u pos 0)
                  (setf (aref (tape3420-upos d) u) (+ pos 4)
                        (aref (tape3420-ulen d) u) (+ pos 4)
                        (aref (tape3420-ufile d) u) (+ (aref (tape3420-ufile d) u) 1)
                        (aref (tape3420-urec d) u) 0
                        (aref (tape3420-uprev d) u) 0)
                  (t3420-build-sense d u 0)
                  (logior +us-ce+ +us-de+)))
            (if (> (+ pos 6) +tape3420-unit-cap+)
                (logior +us-ce+ +us-de+ +us-ux+)
                (progn
                  (t3420-img-w16le d u pos 0)
                  (t3420-img-w16le d u (+ pos 2) (aref (tape3420-uprev d) u))
                  (t3420-img-w8 d u (+ pos 4) +aws-tm+)
                  (t3420-img-w8 d u (+ pos 5) 0)
                  (setf (aref (tape3420-upos d) u) (+ pos 6)
                        (aref (tape3420-ulen d) u) (+ pos 6)
                        (aref (tape3420-ufile d) u) (+ (aref (tape3420-ufile d) u) 1)
                        (aref (tape3420-urec d) u) 0
                        (aref (tape3420-uprev d) u) 0)
                  (t3420-build-sense d u 0)
                  (logior +us-ce+ +us-de+)))))))

(defun t3420-space-file (d u forward-p)
  "Forward-space or backspace until crossing a tape mark (or reaching BOT/EOM)."
  (declare (type tape3420 d) (type u32 u forward-p))
  (let ((st (logior +us-ce+ +us-de+))
        (guard 0))
    (declare (type u32 st guard))
    (loop while (< guard 4096) do
      (setq guard (+ guard 1))
      (if (/= forward-p 0)
          (progn
            (setq st (t3420-read-fwd-record d u 0))
            (when (/= (logand st (logior +us-ux+ +us-uc+)) 0)
              (return)))
          (progn
            (when (= (aref (tape3420-upos d) u) 0)
              (setq st (logior +us-ce+ +us-de+ +us-uc+))
              (return))
            (setq st (t3420-bwd-step d u 0 0))
            (when (/= (logand st (logior +us-ux+ +us-uc+)) 0)
              (return)))))
    ;; Space File succeeds when it crosses a tape mark (clear UX)
    (if (/= (logand st +us-uc+) 0)
        st
        (logior +us-ce+ +us-de+))))

(defun t3420-sense-id (d u count)
  "Fill BUF with 7-byte Sense ID response (3803/3420 or 3480/3490)."
  (declare (type tape3420 d) (type u32 u count))
  (let ((mdl (aref (tape3420-model d) u))
        (n (min count 7)))
    (declare (type u32 mdl n))
    (setf (aref (tape3420-buf d) 0) #xFF)
    (cond
      ((= mdl +tape3420-model-3480+)
       (setf (aref (tape3420-buf d) 1) #x34 (aref (tape3420-buf d) 2) #x80 (aref (tape3420-buf d) 3) #x01
             (aref (tape3420-buf d) 4) #x34 (aref (tape3420-buf d) 5) #x80 (aref (tape3420-buf d) 6) #x02))
      ((= mdl +tape3420-model-3490+)
       (setf (aref (tape3420-buf d) 1) #x34 (aref (tape3420-buf d) 2) #x90 (aref (tape3420-buf d) 3) #x01
             (aref (tape3420-buf d) 4) #x34 (aref (tape3420-buf d) 5) #x90 (aref (tape3420-buf d) 6) #x02))
      (t
       (setf (aref (tape3420-buf d) 1) #x38 (aref (tape3420-buf d) 2) #x03 (aref (tape3420-buf d) 3) #x02
             (aref (tape3420-buf d) 4) #x34 (aref (tape3420-buf d) 5) #x20 (aref (tape3420-buf d) 6) #x08)))
    (setf (tape3420-last-xfer d) n
          (tape3420-residual d) (if (> count n) (- count n) 0))
    (logior +us-ce+ +us-de+)))

(defun t3420-dma-in (d count)
  (declare (type tape3420 d) (type u32 count))
  (when (logbitp 1 (tape3420-ctrl d))
    (let ((pa (tape3420-addr d))
          (n (min count +tape3420-buf-size+)))
      (declare (type u64 pa) (type u32 n))
      (dotimes (i n)
        (setf (aref (tape3420-buf d) i) (dev-dma-read8 (+ pa i))))))
  nil)

(defun t3420-dma-out (d count)
  (declare (type tape3420 d) (type u32 count))
  (when (logbitp 1 (tape3420-ctrl d))
    (let ((pa (tape3420-addr d))
          (n (min count +tape3420-buf-size+)))
      (declare (type u64 pa) (type u32 n))
      (dotimes (i n)
        (dev-dma-write8 (+ pa i) (aref (tape3420-buf d) i)))))
  nil)

(defun tape3420-ccw (d u opcode count)
  "Execute IBM channel command OPCODE with byte COUNT on unit U. Returns S/370 unit status byte."
  (declare (type tape3420 d) (type u32 u opcode count))
  (let* ((u7 (logand u 7))
         (op (logand opcode #xFF))
         (st (logior +us-ce+ +us-de+)))
    (declare (type u32 u7 op st))
    (cond
      ;; Sense works even when offline
      ((= op +ccw-sense+)
       (let ((n (min count 24)))
         (declare (type u32 n))
         (dotimes (i n)
           (setf (aref (tape3420-buf d) i) (tape3420-sense-byte d u7 i)))
         (t3420-dma-out d n)
         (setf (tape3420-last-xfer d) n
               (tape3420-residual d) (if (> count n) (- count n) 0))
         (setq st (logior +us-ce+ +us-de+))))
      ((= op +ccw-sense-id+)
       (setq st (t3420-sense-id d u7 count))
       (t3420-dma-out d (tape3420-last-xfer d)))
      ((= op +ccw-nop+)
       (t3420-build-sense d u7 0)
       (setq st (logior +us-ce+ +us-de+)))
      ;; Offline check for media commands
      ((= (aref (tape3420-online d) u7) 0)
       (t3420-build-sense d u7 +s0-int-req+)
       (setq st (logior +us-ce+ +us-de+ +us-uc+)))
      ((= op +ccw-read+)
       (setf (aref (tape3420-uwrite-last d) u7) 0)
       (setq st (t3420-read-fwd-record d u7 count))
       (when (> (tape3420-last-xfer d) 0)
         (t3420-dma-out d (tape3420-last-xfer d))))
      ((= op +ccw-read-bwd+)
       (setf (aref (tape3420-uwrite-last d) u7) 0)
       (setq st (t3420-bwd-step d u7 1 count))
       (when (> (tape3420-last-xfer d) 0)
         (t3420-dma-out d (tape3420-last-xfer d))))
      ((= op +ccw-write+)
       (t3420-dma-in d count)
       (setq st (t3420-write-record d u7 count)))
      ((= op +ccw-wtm+)
       (setq st (t3420-write-tm d u7)))
      ((= op +ccw-rewind+)
       (setf (aref (tape3420-upos d) u7) 0
             (aref (tape3420-ufile d) u7) 0
             (aref (tape3420-urec d) u7) 0
             (aref (tape3420-uprev d) u7) 0
             (aref (tape3420-uwrite-last d) u7) 0)
       (t3420-build-sense d u7 0)
       (setq st (logior +us-ce+ +us-de+)))
      ((= op +ccw-run+)
       (tape3420-unmount d u7)
       (setq st (logior +us-ce+ +us-de+)))
      ((= op +ccw-erg+)
       (if (= (aref (tape3420-wring d) u7) 0)
           (progn (t3420-build-sense d u7 +s0-cmd-rej+)
                  (setq st (logior +us-ce+ +us-de+ +us-uc+)))
           (progn (t3420-build-sense d u7 0)
                  (setq st (logior +us-ce+ +us-de+)))))
      ((= op +ccw-fsb+)
       (setq st (t3420-read-fwd-record d u7 0)))
      ((= op +ccw-bsb+)
       (setq st (t3420-bwd-step d u7 0 0)))
      ((= op +ccw-fsf+)
       (setq st (t3420-space-file d u7 1)))
      ((= op +ccw-bsf+)
       (setq st (t3420-space-file d u7 0)))
      ;; Mode Set opcodes (low nibble 3 or B, e.g. 0x13..0xDB)
      ((= (logand op #x07) #x03)
       (setf (aref (tape3420-umode d) u7) (wrap 8 op)
             (tape3420-mode d) op)
       (t3420-build-sense d u7 0)
       (setq st (logior +us-ce+ +us-de+)))
      (t
       (dev-refuse d +rf-unknown-ccw+ "tape3420: unsupported CCW " (hex op 2))
       (t3420-build-sense d u7 +s0-cmd-rej+)
       (setq st (logior +us-ce+ +us-de+ +us-uc+))))
    (setf (aref (tape3420-ustatus d) u7) (wrap 8 st)
          (tape3420-count d) (tape3420-residual d))
    (when (logbitp 0 (tape3420-ctrl d))
      (setf (dev-irq d) 1))
    st))

;;; ---- Declared register interface ------------------------------------------

(defun t3420-read-sense-next (d)
  (declare (type tape3420 d))
  (let* ((idx (tape3420-sense-idx d))
         (b (tape3420-sense-byte d (t3420-u d) idx)))
    (declare (type u32 idx b))
    (setf (tape3420-sense-idx d) (if (< (+ idx 1) 24) (+ idx 1) 0))
    b))

(defun t3420-buf-pop (d)
  (declare (type tape3420 d))
  (let* ((idx (logand (tape3420-buf-idx d) #xFFFF))
         (b (aref (tape3420-buf d) idx)))
    (declare (type u32 idx b))
    (setf (tape3420-buf-idx d) (logand (+ idx 1) #xFFFF))
    b))

(defun t3420-buf-push (d v)
  (declare (type tape3420 d) (type u32 v))
  (let ((idx (logand (tape3420-buf-idx d) #xFFFF)))
    (declare (type u32 idx))
    (setf (aref (tape3420-buf d) idx) (wrap 8 v)
          (tape3420-buf-idx d) (logand (+ idx 1) #xFFFF)))
  nil)

(defdevice tape3420 :size 64 :width 32 :state (tape3420 d :declared t))

(defdevreg tape3420 unit       #x00 :keep #x07)
(defdevreg tape3420 cmd        #x04 :keep #xFF
  :write ((tape3420-ccw d (t3420-u d) v (tape3420-count d))))
(defdevreg tape3420 status     #x08 :access :ro
  :read (aref (tape3420-ustatus d) (t3420-u d)))
(defdevreg tape3420 count      #x0C)
(defdevreg tape3420 addr       #x10)
(defdevreg tape3420 mode       #x14 :reset #xC3 :keep #xFF
  :write ((setf (aref (tape3420-umode d) (t3420-u d)) (wrap 8 v))))
(defdevreg tape3420 sense-idx  #x18 :keep #x1F)
(defdevreg tape3420 sense-data #x1C :access :ro :read (t3420-read-sense-next d) :read-acts t)
(defdevreg tape3420 ctrl       #x20 :keep #x03
  :write ((when (not (logbitp 0 v)) (setf (dev-irq d) 0))))
(defdevreg tape3420 pos        #x24 :access :ro :read (aref (tape3420-upos d) (t3420-u d)))
(defdevreg tape3420 file-no    #x28 :access :ro :read (aref (tape3420-ufile d) (t3420-u d)))
(defdevreg tape3420 rec-no     #x2C :access :ro :read (aref (tape3420-urec d) (t3420-u d)))
(defdevreg tape3420 buf-idx    #x30 :keep #xFFFF)
(defdevreg tape3420 buf-in     #x34 :access :ro :read (t3420-buf-pop d) :read-acts t)
(defdevreg tape3420 buf-out    #x34 :access :wo :keep 0 :write ((t3420-buf-push d v)))

(define-device-access tape3420)

(defun tape3420-reset (d)
  (declare (type tape3420 d))
  (dev-reset d)
  (tape3420-registers-reset d)
  (setf (tape3420-last-xfer d) 0 (tape3420-residual d) 0)
  (dotimes (u +tape3420-units+)
    (setf (aref (tape3420-ustatus d) u) 0
          (aref (tape3420-umode d) u) #xC3
          (aref (tape3420-upos d) u) 0
          (aref (tape3420-ufile d) u) 0
          (aref (tape3420-urec d) u) 0
          (aref (tape3420-uprev d) u) 0
          (aref (tape3420-udelay d) u) 0
          (aref (tape3420-uwrite-last d) u) 0)
    (t3420-build-sense d u 0))
  nil)

(defun tape3420-tick (d cycles)
  (declare (type tape3420 d) (type u32 cycles))
  (dotimes (u +tape3420-units+)
    (let ((rem (aref (tape3420-udelay d) u)))
      (declare (type u32 rem))
      (when (> rem 0)
        (if (<= rem cycles)
            (progn
              (setf (aref (tape3420-udelay d) u) 0)
              (when (logbitp 0 (tape3420-ctrl d))
                (setf (dev-irq d) 1)))
            (setf (aref (tape3420-udelay d) u) (- rem cycles))))))
  nil)

(defun tape3420-irq-p (d)
  (declare (type tape3420 d))
  (if (/= (dev-irq d) 0) 1 0))
