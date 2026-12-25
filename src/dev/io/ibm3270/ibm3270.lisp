;;;; ibm3270.lisp - IBM 3270 / 3274 local channel display controller & 3215 / 1052 console typewriter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (Ibm360/ibm360_con.c), [S370POP] chapter 12, and
;;;; IBM 3270 Information Display System Data Stream Programmer's Reference
;;;; (GA23-0059) *(unverified: details from memory and SIMH)*.

(in-package :dev.io.ibm3270)

(defconstant +ibm3270-mode-3270+ 0)
(defconstant +ibm3270-mode-3215+ 1)

;; 3270 local channel CCWs
(defconstant +ibm3270-ccw-write+ #x01)
(defconstant +ibm3270-ccw-rb+ #x02)     ; Read Buffer
(defconstant +ibm3270-ccw-nop+ #x03)
(defconstant +ibm3270-ccw-sense+ #x04)
(defconstant +ibm3270-ccw-ew+ #x05)     ; Erase/Write
(defconstant +ibm3270-ccw-rm+ #x06)     ; Read Modified
(defconstant +ibm3270-ccw-ewa+ #x0D)    ; Erase/Write Alternate
(defconstant +ibm3270-ccw-rma+ #x0E)    ; Read Modified All
(defconstant +ibm3270-ccw-eau+ #x0F)    ; Erase All Unprotected
(defconstant +ibm3270-ccw-wsf+ #x11)    ; Write Structured Field
(defconstant +ibm3270-ccw-sense-id+ #xE4)

;; 3215 / 1052 console CCWs
(defconstant +ibm3215-ccw-write-cr+ #x09)
(defconstant +ibm3215-ccw-read+ #x0A)
(defconstant +ibm3215-ccw-alarm+ #x0B)

;; 3270 Data Stream Orders
(defconstant +ord-pt+ #x05)             ; Program Tab
(defconstant +ord-ge+ #x08)             ; Graphic Escape
(defconstant +ord-sba+ #x11)            ; Set Buffer Address
(defconstant +ord-eua+ #x12)            ; Erase Unprotected to Address
(defconstant +ord-ic+ #x13)             ; Insert Cursor
(defconstant +ord-sf+ #x1D)             ; Start Field
(defconstant +ord-sfe+ #x29)            ; Start Field Extended
(defconstant +ord-ra+ #x3C)             ; Repeat to Address

;; Field attribute bits
(defconstant +attr-prot+ #x20)          ; Protected field
(defconstant +attr-num+ #x10)           ; Numeric field
(defconstant +attr-mdt+ #x01)           ; Modified Data Tag

;; AID bytes
(defconstant +aid-none+ #x60)
(defconstant +aid-enter+ #x7D)
(defconstant +aid-clear+ #x6D)
(defconstant +aid-pa1+ #x6C)
(defconstant +aid-pa2+ #x6E)
(defconstant +aid-pa3+ #x6B)
(defconstant +aid-pf1+ #xF1)
(defconstant +aid-pf2+ #xF2)
(defconstant +aid-pf3+ #xF3)
(defconstant +aid-pf12+ #x7C)
(defconstant +aid-sysreq+ #xF0)

;; S/370 unit status
(defconstant +us-attn+ #x80)
(defconstant +us-ce+ #x08)
(defconstant +us-de+ #x04)
(defconstant +us-uc+ #x02)

(defconstant +rf-unknown-ccw+ 0)

(defmacro i3270-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

;; 6-bit -> EBCDIC 3270 buffer address translation table (64 entries)
(declaim (type (simple-array u8 (64)) *sba-code-table*))
(defparameter *sba-code-table*
  (make-array 64 :element-type 'u8 :initial-contents
    '(#x40 #xC1 #xC2 #xC3 #xC4 #xC5 #xC6 #xC7
      #xC8 #xC9 #x4A #x4B #x4C #x4D #x4E #x4F
      #x50 #xD1 #xD2 #xD3 #xD4 #xD5 #xD6 #xD7
      #xD8 #xD9 #x5A #x5B #x5C #x5D #x5E #x5F
      #x60 #x61 #xE2 #xE3 #xE4 #xE5 #xE6 #xE7
      #xE8 #xE9 #x6A #x6B #x6C #x6D #x6E #x6F
      #xF0 #xF1 #xF2 #xF3 #xF4 #xF5 #xF6 #xF7
      #xF8 #xF9 #x7A #x7B #x7C #x7D #x7E #x7F)))

(defstruct (ibm3270 (:include dev))
  ;; Declared register backing slots
  (mode 0 :type u32)                    ; 0 = 3270/3274, 1 = 3215/1052
  (cmd 0 :type u32)
  (count 0 :type u32)
  (scr-addr 0 :type u32)
  (io-idx 0 :type u32)
  (io-len 0 :type u32)
  (ctrl #x21 :type u32)                 ; bit 0: IRQ en, bits 7:4: model (2/3/4/5)
  ;; Internal controller state
  (status 0 :type u8)
  (sense 0 :type u8)
  (aid +aid-none+ :type u8)
  (rows 24 :type u32)
  (cols 80 :type u32)
  (buf-size 1920 :type u32)
  (cur-addr 0 :type u32)                ; current data-stream buffer address
  (cursor 0 :type u32)                  ; visible cursor address
  (kb-locked 0 :type u8)
  (alarm 0 :type u8)
  (attn-pend 0 :type u8)
  ;; EBCDIC screen buffer + per-cell attribute flag (1 = start-field attribute byte)
  (screen (i3270-arr u8 4096 0) :type (simple-array u8 (4096)))
  (is-attr (i3270-arr u8 4096 0) :type (simple-array u8 (4096)))
  ;; Channel I/O staging buffer (4096 bytes)
  (io-buf (i3270-arr u8 4096 0) :type (simple-array u8 (4096)))
  ;; 3215/1052 console TX & RX ring buffers (256 bytes each)
  (con-tx (i3270-arr u8 256 0) :type (simple-array u8 (256)))
  (con-tx-h 0 :type u32)
  (con-tx-n 0 :type u32)
  (con-rx (i3270-arr u8 256 0) :type (simple-array u8 (256)))
  (con-rx-h 0 :type u32)
  (con-rx-n 0 :type u32))

(defun ibm3270-encode-sba (addr)
  "Encode 12-bit buffer address ADDR as two 3270 EBCDIC bytes packed (hi << 8) | lo."
  (declare (type u32 addr))
  (let ((hi (aref *sba-code-table* (logand (ash addr -6) #x3F)))
        (lo (aref *sba-code-table* (logand addr #x3F))))
    (declare (type u32 hi lo))
    (logior (ash hi 8) lo)))

(defun ibm3270-decode-sba (b1 b2)
  "Decode 3270 2-byte buffer address (14-bit binary when bits 7:6 of B1 = 00, else 12-bit 6+6)."
  (declare (type u32 b1 b2))
  (if (= (logand b1 #xC0) 0)
      (logior (ash (logand b1 #x3F) 8) (logand b2 #xFF))
      (logior (ash (logand b1 #x3F) 6) (logand b2 #x3F))))

(defun i3270-wrap-addr (d addr)
  (declare (type ibm3270 d) (type u32 addr))
  (let ((sz (ibm3270-buf-size d)))
    (declare (type u32 sz))
    (if (= sz 0) 0 (mod addr sz))))

(defun i3270-clear-screen (d alt-p)
  (declare (type ibm3270 d) (type u32 alt-p))
  (let ((mdl (logand (ash (ibm3270-ctrl d) -4) #x0F)))
    (declare (type u32 mdl))
    (if (= alt-p 0)
        (setf (ibm3270-rows d) 24 (ibm3270-cols d) 80)
        (cond ((= mdl 3) (setf (ibm3270-rows d) 32 (ibm3270-cols d) 80))
              ((= mdl 4) (setf (ibm3270-rows d) 43 (ibm3270-cols d) 80))
              ((= mdl 5) (setf (ibm3270-rows d) 27 (ibm3270-cols d) 132))
              (t         (setf (ibm3270-rows d) 24 (ibm3270-cols d) 80))))
    (setf (ibm3270-buf-size d) (min (* (ibm3270-rows d) (ibm3270-cols d)) 4096)
          (ibm3270-cur-addr d) 0
          (ibm3270-cursor d) 0)
    (dotimes (i 4096)
      (setf (aref (ibm3270-screen d) i) 0
            (aref (ibm3270-is-attr d) i) 0)))
  nil)

(defun i3270-find-field-attr (d pos)
  "Return the attribute byte governing cell POS (or 0 if unformatted)."
  (declare (type ibm3270 d) (type u32 pos))
  (let ((sz (ibm3270-buf-size d))
        (i pos))
    (declare (type u32 sz i))
    (dotimes (step sz)
      (declare (type u32 step))
      (when (/= (aref (ibm3270-is-attr d) i) 0)
        (return-from i3270-find-field-attr (aref (ibm3270-screen d) i)))
      (setq i (if (= i 0) (- sz 1) (- i 1))))
    0))

(defun i3270-reset-all-mdt (d)
  (declare (type ibm3270 d))
  (let ((sz (ibm3270-buf-size d)))
    (declare (type u32 sz))
    (dotimes (i sz)
      (when (/= (aref (ibm3270-is-attr d) i) 0)
        (setf (aref (ibm3270-screen d) i) (logand (aref (ibm3270-screen d) i) #xFE)))))
  nil)

(defun i3270-erase-unprotected (d from-pos to-pos)
  (declare (type ibm3270 d) (type u32 from-pos to-pos))
  (let ((sz (ibm3270-buf-size d))
        (p (i3270-wrap-addr d from-pos))
        (target (i3270-wrap-addr d to-pos))
        (guard 0))
    (declare (type u32 sz p target guard))
    (loop while (< guard sz) do
      (setq guard (+ guard 1))
      (when (= (aref (ibm3270-is-attr d) p) 0)
        (let ((attr (i3270-find-field-attr d p)))
          (declare (type u32 attr))
          (when (= (logand attr +attr-prot+) 0)
            (setf (aref (ibm3270-screen d) p) 0))))
      (setq p (i3270-wrap-addr d (+ p 1)))
      (when (= p target) (return))))
  nil)

(defun i3270-parse-write-stream (d count)
  "Parse WCC and 3270 data stream orders from IO-BUF (COUNT bytes)."
  (declare (type ibm3270 d) (type u32 count))
  (let ((n (min count 4096))
        (idx 0))
    (declare (type u32 n idx))
    (when (> n 0)
      ;; First byte is WCC
      (let ((wcc (aref (ibm3270-io-buf d) 0)))
        (declare (type u32 wcc))
        (setq idx 1)
        (when (logbitp 2 wcc) (setf (ibm3270-alarm d) 1))
        (when (logbitp 1 wcc) (setf (ibm3270-kb-locked d) 0))
        (when (logbitp 0 wcc) (i3270-reset-all-mdt d)))
      (loop while (< idx n) do
        (let ((b (aref (ibm3270-io-buf d) idx)))
          (declare (type u32 b))
          (setq idx (+ idx 1))
          (cond
            ((= b +ord-sba+)
             (when (<= (+ idx 2) n)
               (let ((b1 (aref (ibm3270-io-buf d) idx))
                     (b2 (aref (ibm3270-io-buf d) (+ idx 1))))
                 (declare (type u32 b1 b2))
                 (setq idx (+ idx 2))
                 (setf (ibm3270-cur-addr d) (i3270-wrap-addr d (ibm3270-decode-sba b1 b2))))))
            ((= b +ord-sf+)
             (when (< idx n)
               (let ((attr (aref (ibm3270-io-buf d) idx))
                     (p (ibm3270-cur-addr d)))
                 (declare (type u32 attr p))
                 (setq idx (+ idx 1))
                 (setf (aref (ibm3270-screen d) p) (wrap 8 attr)
                       (aref (ibm3270-is-attr d) p) 1
                       (ibm3270-cur-addr d) (i3270-wrap-addr d (+ p 1))))))
            ((= b +ord-sfe+)
             (when (< idx n)
               (let ((pairs (aref (ibm3270-io-buf d) idx))
                     (attr #x00)
                     (p (ibm3270-cur-addr d)))
                 (declare (type u32 pairs attr p))
                 (setq idx (+ idx 1))
                 (dotimes (k pairs)
                   (declare (type u32 k))
                   (when (<= (+ idx 2) n)
                     (let ((tp (aref (ibm3270-io-buf d) idx))
                           (val (aref (ibm3270-io-buf d) (+ idx 1))))
                       (declare (type u32 tp val))
                       (when (= tp #xC0) (setq attr val))
                       (setq idx (+ idx 2)))))
                 (setf (aref (ibm3270-screen d) p) (wrap 8 attr)
                       (aref (ibm3270-is-attr d) p) 1
                       (ibm3270-cur-addr d) (i3270-wrap-addr d (+ p 1))))))
            ((= b +ord-ic+)
             (setf (ibm3270-cursor d) (ibm3270-cur-addr d)))
            ((= b +ord-ra+)
             (when (<= (+ idx 3) n)
               (let* ((b1 (aref (ibm3270-io-buf d) idx))
                      (b2 (aref (ibm3270-io-buf d) (+ idx 1)))
                      (ch (aref (ibm3270-io-buf d) (+ idx 2)))
                      (target (i3270-wrap-addr d (ibm3270-decode-sba b1 b2)))
                      (p (ibm3270-cur-addr d))
                      (guard 0)
                      (sz (ibm3270-buf-size d)))
                 (declare (type u32 b1 b2 ch target p guard sz))
                 (setq idx (+ idx 3))
                 (loop while (< guard sz) do
                   (setq guard (+ guard 1))
                   (setf (aref (ibm3270-screen d) p) (wrap 8 ch)
                         (aref (ibm3270-is-attr d) p) 0)
                   (setq p (i3270-wrap-addr d (+ p 1)))
                   (when (= p target) (return)))
                 (setf (ibm3270-cur-addr d) target))))
            ((= b +ord-eua+)
             (when (<= (+ idx 2) n)
               (let* ((b1 (aref (ibm3270-io-buf d) idx))
                      (b2 (aref (ibm3270-io-buf d) (+ idx 1)))
                      (target (i3270-wrap-addr d (ibm3270-decode-sba b1 b2))))
                 (declare (type u32 b1 b2 target))
                 (setq idx (+ idx 2))
                 (i3270-erase-unprotected d (ibm3270-cur-addr d) target)
                 (setf (ibm3270-cur-addr d) target))))
            ((= b +ord-pt+)
             ;; Advance to first cell after next unprotected attribute byte
             (let ((p (ibm3270-cur-addr d))
                   (sz (ibm3270-buf-size d))
                   (found 0))
               (declare (type u32 p sz found))
               (dotimes (step sz)
                 (declare (type u32 step))
                 (when (and (/= (aref (ibm3270-is-attr d) p) 0)
                            (= (logand (aref (ibm3270-screen d) p) +attr-prot+) 0))
                   (setf (ibm3270-cur-addr d) (i3270-wrap-addr d (+ p 1)))
                   (setq found 1)
                   (return))
                 (setq p (i3270-wrap-addr d (+ p 1))))
               (when (= found 0) (setf (ibm3270-cur-addr d) 0))))
            ((= b +ord-ge+)
             (when (< idx n)
               (let ((ch (aref (ibm3270-io-buf d) idx))
                     (p (ibm3270-cur-addr d)))
                 (declare (type u32 ch p))
                 (setq idx (+ idx 1))
                 (setf (aref (ibm3270-screen d) p) (wrap 8 ch)
                       (aref (ibm3270-is-attr d) p) 0
                       (ibm3270-cur-addr d) (i3270-wrap-addr d (+ p 1))))))
            (t
             ;; Regular EBCDIC character
             (let ((p (ibm3270-cur-addr d)))
               (declare (type u32 p))
               (setf (aref (ibm3270-screen d) p) (wrap 8 b)
                     (aref (ibm3270-is-attr d) p) 0
                     (ibm3270-cur-addr d) (i3270-wrap-addr d (+ p 1))))))))))
  nil)

(defun i3270-build-read-buffer (d max-count)
  "Build Read Buffer response: AID + 2-byte cursor SBA + full screen buffer."
  (declare (type ibm3270 d) (type u32 max-count))
  (let* ((lim (min max-count 4096))
         (sba (ibm3270-encode-sba (ibm3270-cursor d)))
         (sz (ibm3270-buf-size d))
         (out 0))
    (declare (type u32 lim sba sz out))
    (when (< out lim) (setf (aref (ibm3270-io-buf d) out) (ibm3270-aid d) out (+ out 1)))
    (when (< out lim) (setf (aref (ibm3270-io-buf d) out) (wrap 8 (ash sba -8)) out (+ out 1)))
    (when (< out lim) (setf (aref (ibm3270-io-buf d) out) (wrap 8 sba) out (+ out 1)))
    (dotimes (i sz)
      (when (>= out lim) (return))
      (if (/= (aref (ibm3270-is-attr d) i) 0)
          (progn
            (setf (aref (ibm3270-io-buf d) out) +ord-sf+ out (+ out 1))
            (when (< out lim)
              (setf (aref (ibm3270-io-buf d) out) (aref (ibm3270-screen d) i) out (+ out 1))))
          (setf (aref (ibm3270-io-buf d) out) (aref (ibm3270-screen d) i) out (+ out 1))))
    (setf (ibm3270-io-len d) out (ibm3270-io-idx d) 0)
    out))

(defun i3270-build-read-modified (d max-count)
  "Build Read Modified response: AID + cursor SBA + each MDT-marked field."
  (declare (type ibm3270 d) (type u32 max-count))
  (let* ((lim (min max-count 4096))
         (aid (ibm3270-aid d))
         (sba (ibm3270-encode-sba (ibm3270-cursor d)))
         (sz (ibm3270-buf-size d))
         (out 0))
    (declare (type u32 lim aid sba sz out))
    (when (< out lim) (setf (aref (ibm3270-io-buf d) out) (wrap 8 aid) out (+ out 1)))
    ;; Short-read AIDs (Clear, PA1-3) send only the AID byte
    (unless (or (= aid +aid-clear+) (= aid +aid-pa1+) (= aid +aid-pa2+) (= aid +aid-pa3+))
      (when (< out lim) (setf (aref (ibm3270-io-buf d) out) (wrap 8 (ash sba -8)) out (+ out 1)))
      (when (< out lim) (setf (aref (ibm3270-io-buf d) out) (wrap 8 sba) out (+ out 1)))
      (let ((i 0))
        (declare (type u32 i))
        (loop while (< i sz) do
          (if (and (/= (aref (ibm3270-is-attr d) i) 0)
                   (/= (logand (aref (ibm3270-screen d) i) +attr-mdt+) 0))
              (let* ((fstart (i3270-wrap-addr d (+ i 1)))
                     (fsba (ibm3270-encode-sba fstart))
                     (p fstart))
                (declare (type u32 fstart fsba p))
                (when (<= (+ out 3) lim)
                  (setf (aref (ibm3270-io-buf d) out) +ord-sba+
                        (aref (ibm3270-io-buf d) (+ out 1)) (wrap 8 (ash fsba -8))
                        (aref (ibm3270-io-buf d) (+ out 2)) (wrap 8 fsba)
                        out (+ out 3)))
                (loop while (and (< p sz) (= (aref (ibm3270-is-attr d) p) 0)) do
                  (let ((ch (aref (ibm3270-screen d) p)))
                    (declare (type u32 ch))
                    (when (and (/= ch 0) (< out lim))
                      (setf (aref (ibm3270-io-buf d) out) (wrap 8 ch) out (+ out 1))))
                  (setq p (+ p 1)))
                (setq i p))
              (setq i (+ i 1))))))
    (setf (ibm3270-io-len d) out (ibm3270-io-idx d) 0)
    out))

(defun i3270-con-tx-push (d b)
  (declare (type ibm3270 d) (type u32 b))
  (when (< (ibm3270-con-tx-n d) 256)
    (let ((pos (logand (+ (ibm3270-con-tx-h d) (ibm3270-con-tx-n d)) 255)))
      (declare (type u32 pos))
      (setf (aref (ibm3270-con-tx d) pos) (wrap 8 b)
            (ibm3270-con-tx-n d) (+ (ibm3270-con-tx-n d) 1))))
  nil)

(defun ibm3270-console-take-tx (d)
  "Pop next EBCDIC byte written to 3215/1052 console -> byte + 256, or 0 if empty."
  (declare (type ibm3270 d))
  (if (= (ibm3270-con-tx-n d) 0)
      0
      (let* ((h (ibm3270-con-tx-h d))
             (b (aref (ibm3270-con-tx d) h)))
        (declare (type u32 h b))
        (setf (ibm3270-con-tx-h d) (logand (+ h 1) 255)
              (ibm3270-con-tx-n d) (- (ibm3270-con-tx-n d) 1))
        (+ b 256))))

(defun ibm3270-console-push-rx (d b)
  "Push EBCDIC byte B into 3215/1052 console keyboard input queue."
  (declare (type ibm3270 d) (type u32 b))
  (if (>= (ibm3270-con-rx-n d) 256)
      0
      (let ((pos (logand (+ (ibm3270-con-rx-h d) (ibm3270-con-rx-n d)) 255)))
        (declare (type u32 pos))
        (setf (aref (ibm3270-con-rx d) pos) (wrap 8 b)
              (ibm3270-con-rx-n d) (+ (ibm3270-con-rx-n d) 1))
        1)))

(defun ibm3270-key-aid (d aid-code)
  "Operator presses a 3270 AID key (Enter, PF1..24, PA1..3, Clear, SysReq). Raises Attention."
  (declare (type ibm3270 d) (type u32 aid-code))
  (setf (ibm3270-aid d) (wrap 8 aid-code)
        (ibm3270-kb-locked d) 1
        (ibm3270-attn-pend d) 1
        (ibm3270-status d) (logior (ibm3270-status d) +us-attn+))
  (when (logbitp 0 (ibm3270-ctrl d))
    (setf (dev-irq d) 1))
  nil)

(defun ibm3270-type-ebcdic (d ch)
  "Operator types EBCDIC character CH at cursor if in an unprotected field; sets field MDT."
  (declare (type ibm3270 d) (type u32 ch))
  (let* ((p (ibm3270-cursor d))
         (sz (ibm3270-buf-size d))
         (i p))
    (declare (type u32 p sz i))
    (when (= (aref (ibm3270-is-attr d) p) 0)
      (let ((attr-pos #xFFFFFFFF))
        (declare (type u32 attr-pos))
        (dotimes (step sz)
          (declare (type u32 step))
          (when (/= (aref (ibm3270-is-attr d) i) 0)
            (setq attr-pos i)
            (return))
          (setq i (if (= i 0) (- sz 1) (- i 1))))
        (when (or (= attr-pos #xFFFFFFFF)
                  (= (logand (aref (ibm3270-screen d) attr-pos) +attr-prot+) 0))
          (setf (aref (ibm3270-screen d) p) (wrap 8 ch)
                (ibm3270-cursor d) (i3270-wrap-addr d (+ p 1)))
          (when (/= attr-pos #xFFFFFFFF)
            (setf (aref (ibm3270-screen d) attr-pos)
                  (logior (aref (ibm3270-screen d) attr-pos) +attr-mdt+)))))))
  nil)

(defun ibm3270-ccw (d opcode count)
  "Execute IBM 3270 or 3215/1052 channel command OPCODE with byte COUNT. Returns S/370 unit status."
  (declare (type ibm3270 d) (type u32 opcode count))
  (let ((op (logand opcode #xFF))
        (st (logior +us-ce+ +us-de+)))
    (declare (type u32 op st))
    (setf (ibm3270-attn-pend d) 0)
    (if (= (ibm3270-mode d) +ibm3270-mode-3215+)
        ;; 3215 / 1052 console typewriter CCWs
        (cond
          ((or (= op +ibm3270-ccw-write+) (= op +ibm3215-ccw-write-cr+))
           (let ((n (min count 4096)))
             (declare (type u32 n))
             (dotimes (i n) (i3270-con-tx-push d (aref (ibm3270-io-buf d) i)))
             (when (= op +ibm3215-ccw-write-cr+) (i3270-con-tx-push d #x15)) ; EBCDIC NL
             (setf (ibm3270-sense d) 0)))
          ((= op +ibm3215-ccw-read+)
           (let ((n (min count (ibm3270-con-rx-n d))))
             (declare (type u32 n))
             (dotimes (i n)
               (let ((h (ibm3270-con-rx-h d)))
                 (declare (type u32 h))
                 (setf (aref (ibm3270-io-buf d) i) (aref (ibm3270-con-rx d) h)
                       (ibm3270-con-rx-h d) (logand (+ h 1) 255)
                       (ibm3270-con-rx-n d) (- (ibm3270-con-rx-n d) 1))))
             (setf (ibm3270-io-len d) n (ibm3270-io-idx d) 0 (ibm3270-sense d) 0)))
          ((= op +ibm3215-ccw-alarm+)
           (setf (ibm3270-alarm d) 1 (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-nop+)
           (setf (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-sense+)
           (setf (aref (ibm3270-io-buf d) 0) (ibm3270-sense d)
                 (ibm3270-io-len d) 1 (ibm3270-io-idx d) 0))
          (t
           (dev-refuse d +rf-unknown-ccw+ "ibm3270: unsupported 3215 CCW " (hex op 2))
           (setf (ibm3270-sense d) #x80)
           (setq st (logior +us-ce+ +us-de+ +us-uc+))))
        ;; 3270 / 3274 local display controller CCWs
        (cond
          ((= op +ibm3270-ccw-write+)
           (i3270-parse-write-stream d count)
           (setf (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-ew+)
           (i3270-clear-screen d 0)
           (i3270-parse-write-stream d count)
           (setf (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-ewa+)
           (i3270-clear-screen d 1)
           (i3270-parse-write-stream d count)
           (setf (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-eau+)
           (i3270-erase-unprotected d 0 0)
           (setf (ibm3270-kb-locked d) 0 (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-rb+)
           (i3270-build-read-buffer d count)
           (setf (ibm3270-sense d) 0))
          ((or (= op +ibm3270-ccw-rm+) (= op +ibm3270-ccw-rma+))
           (i3270-build-read-modified d count)
           (setf (ibm3270-sense d) 0))
          ((= op +ibm3270-ccw-wsf+)
           ;; Handle Read Partition Query (structured field ID 0x01, PID 0xFF, QCODE 0x02)
           (setf (ibm3270-sense d) 0)
           (when (and (>= count 5) (= (aref (ibm3270-io-buf d) 2) #x01))
             ;; Queue AID = 0x88 (Structured Field) for Read Modified query reply
             (setf (ibm3270-aid d) #x88 (ibm3270-attn-pend d) 1)))
          ((= op +ibm3270-ccw-sense+)
           (setf (aref (ibm3270-io-buf d) 0) (ibm3270-sense d)
                 (ibm3270-io-len d) 1 (ibm3270-io-idx d) 0))
          ((= op +ibm3270-ccw-sense-id+)
           ;; 3274-1A control unit + 3278-2 display
           (setf (aref (ibm3270-io-buf d) 0) #xFF
                 (aref (ibm3270-io-buf d) 1) #x32 (aref (ibm3270-io-buf d) 2) #x74 (aref (ibm3270-io-buf d) 3) #x01
                 (aref (ibm3270-io-buf d) 4) #x32 (aref (ibm3270-io-buf d) 5) #x78 (aref (ibm3270-io-buf d) 6) #x02
                 (ibm3270-io-len d) (min count 7) (ibm3270-io-idx d) 0))
          ((= op +ibm3270-ccw-nop+)
           (setf (ibm3270-sense d) 0))
          (t
           (dev-refuse d +rf-unknown-ccw+ "ibm3270: unsupported 3270 CCW " (hex op 2))
           (setf (ibm3270-sense d) #x80)
           (setq st (logior +us-ce+ +us-de+ +us-uc+)))))
    (setf (ibm3270-status d) (wrap 8 st))
    (when (logbitp 0 (ibm3270-ctrl d))
      (setf (dev-irq d) 1))
    st))

(defun ibm3270-screen-get (d pos)
  (declare (type ibm3270 d) (type u32 pos))
  (aref (ibm3270-screen d) (logand pos #xFFF)))

(defun ibm3270-screen-attr-p (d pos)
  (declare (type ibm3270 d) (type u32 pos))
  (aref (ibm3270-is-attr d) (logand pos #xFFF)))

(defun ibm3270-cursor-pos (d)
  (declare (type ibm3270 d))
  (ibm3270-cursor d))

(defun ibm3270-io-get (d idx)
  (declare (type ibm3270 d) (type u32 idx))
  (aref (ibm3270-io-buf d) (logand idx #xFFF)))

(defun ibm3270-io-set (d idx v)
  (declare (type ibm3270 d) (type u32 idx v))
  (setf (aref (ibm3270-io-buf d) (logand idx #xFFF)) (wrap 8 v))
  nil)

(defun ibm3270-io-count (d)
  (declare (type ibm3270 d))
  (ibm3270-io-len d))

;;; ---- Declared register interface ------------------------------------------

(defun i3270-io-pop (d)
  (declare (type ibm3270 d))
  (let* ((idx (logand (ibm3270-io-idx d) #xFFF))
         (b (aref (ibm3270-io-buf d) idx)))
    (declare (type u32 idx b))
    (setf (ibm3270-io-idx d) (logand (+ idx 1) #xFFF))
    b))

(defun i3270-io-push (d v)
  (declare (type ibm3270 d) (type u32 v))
  (let ((idx (logand (ibm3270-io-idx d) #xFFF)))
    (declare (type u32 idx))
    (setf (aref (ibm3270-io-buf d) idx) (wrap 8 v)
          (ibm3270-io-idx d) (logand (+ idx 1) #xFFF)))
  nil)

(defun i3270-con-rx-pop (d)
  (declare (type ibm3270 d))
  (if (= (ibm3270-con-rx-n d) 0)
      0
      (let* ((h (ibm3270-con-rx-h d))
             (b (aref (ibm3270-con-rx d) h)))
        (declare (type u32 h b))
        (setf (ibm3270-con-rx-h d) (logand (+ h 1) 255)
              (ibm3270-con-rx-n d) (- (ibm3270-con-rx-n d) 1))
        b)))

(defdevice ibm3270 :size 64 :width 32 :state (ibm3270 d :declared t))

(defdevreg ibm3270 mode     #x00 :keep #x01)
(defdevreg ibm3270 cmd      #x04 :keep #xFF :write ((ibm3270-ccw d v (ibm3270-count d))))
(defdevreg ibm3270 status   #x08 :access :ro :read (ibm3270-status d))
(defdevreg ibm3270 count    #x0C :keep #xFFFF)
(defdevreg ibm3270 sense    #x10 :access :ro :read (ibm3270-sense d))
(defdevreg ibm3270 aid      #x14 :access :ro :read (ibm3270-aid d))
(defdevreg ibm3270 cursor   #x18 :access :ro :read (ibm3270-cursor d))
(defdevreg ibm3270 geom     #x1C :access :ro :read (logior (ash (ibm3270-rows d) 16) (ibm3270-cols d)))
(defdevreg ibm3270 scr-addr #x20 :keep #xFFF)
(defdevreg ibm3270 scr-in   #x24 :access :ro :read (aref (ibm3270-screen d) (logand (ibm3270-scr-addr d) #xFFF)))
(defdevreg ibm3270 scr-out  #x24 :access :wo :keep 0
  :write ((setf (aref (ibm3270-screen d) (logand (ibm3270-scr-addr d) #xFFF)) (wrap 8 v))))
(defdevreg ibm3270 io-idx   #x28 :keep #xFFF)
(defdevreg ibm3270 io-len   #x2C :keep #x1FFF)
(defdevreg ibm3270 io-in    #x30 :access :ro :read (i3270-io-pop d) :read-acts t)
(defdevreg ibm3270 io-out   #x30 :access :wo :keep 0 :write ((i3270-io-push d v)))
(defdevreg ibm3270 con-rx   #x34 :access :ro :read (i3270-con-rx-pop d) :read-acts t)
(defdevreg ibm3270 con-tx   #x34 :access :wo :keep 0 :write ((i3270-con-tx-push d v)))
(defdevreg ibm3270 ctrl     #x38 :reset #x21 :keep #xFF
  :write ((when (not (logbitp 0 v)) (setf (dev-irq d) 0))))
(defdevreg ibm3270 flags    #x3C :access :ro
  :read (logior (ibm3270-kb-locked d)
                (ash (ibm3270-alarm d) 1)
                (ash (ibm3270-attn-pend d) 2)
                (ash (ibm3270-con-tx-n d) 8)
                (ash (ibm3270-con-rx-n d) 16)))

(define-device-access ibm3270)

(defun ibm3270-reset (d)
  (declare (type ibm3270 d))
  (dev-reset d)
  (ibm3270-registers-reset d)
  (setf (ibm3270-status d) 0 (ibm3270-sense d) 0 (ibm3270-aid d) +aid-none+
        (ibm3270-kb-locked d) 0 (ibm3270-alarm d) 0 (ibm3270-attn-pend d) 0
        (ibm3270-con-tx-h d) 0 (ibm3270-con-tx-n d) 0
        (ibm3270-con-rx-h d) 0 (ibm3270-con-rx-n d) 0)
  (i3270-clear-screen d 0)
  nil)

(defun ibm3270-tick (d cycles)
  (declare (type ibm3270 d) (type u32 cycles))
  (declare (ignore cycles))
  (when (and (/= (ibm3270-attn-pend d) 0) (logbitp 0 (ibm3270-ctrl d)))
    (setf (dev-irq d) 1))
  nil)

(defun ibm3270-irq-p (d)
  (declare (type ibm3270 d))
  (if (/= (dev-irq d) 0) 1 0))
