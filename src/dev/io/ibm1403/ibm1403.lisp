;;;; ibm1403.lisp - IBM 1403 / 3211 line printer & IBM 2540 / 2501 / 3505 / 3525 card reader/punch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (Ibm360/ibm360_lpr.c, ibm360_cdr.c, ibm360_cdp.c),
;;;; [S370POP] chapter 12, and IBM 2821 Control Unit Component Description
;;;; (GA24-3312) / IBM 3211 Printer Reference (GA24-3543) *(unverified:
;;;; details from memory and SIMH)*.

(in-package :dev.io.ibm1403)

(defconstant +ibm1403-dev-lpr+ 0)
(defconstant +ibm1403-dev-cdr+ 1)
(defconstant +ibm1403-dev-cdp+ 2)

;; Line printer CCW opcodes (1403 / 3211)
(defconstant +lpr-ccw-write-nosp+ #x01)
(defconstant +lpr-ccw-write-sp1+ #x09)
(defconstant +lpr-ccw-write-sp2+ #x11)
(defconstant +lpr-ccw-write-sp3+ #x19)
(defconstant +lpr-ccw-sp1-imm+ #x0B)
(defconstant +lpr-ccw-sp2-imm+ #x13)
(defconstant +lpr-ccw-sp3-imm+ #x1B)
(defconstant +lpr-ccw-skip-ch1+ #x89)
(defconstant +lpr-ccw-skip-ch1-imm+ #x8B)
(defconstant +lpr-ccw-fold+ #x23)
(defconstant +lpr-ccw-unfold+ #x43)
(defconstant +lpr-ccw-load-fcb+ #x63)
(defconstant +lpr-ccw-block-dc+ #x73)
(defconstant +lpr-ccw-unblock-dc+ #x7B)
(defconstant +lpr-ccw-load-ucs+ #xFB)

;; Card reader / punch CCW opcodes (2540 / 2501 / 3505 / 3525)
(defconstant +cdr-ccw-read+ #x02)       ; Read Feed, Select Stacker 0 (normal)
(defconstant +cdr-ccw-read-s1+ #x42)    ; Read Feed, Select Stacker 1
(defconstant +cdr-ccw-read-s2+ #x82)    ; Read Feed, Select Stacker 2
(defconstant +cdr-ccw-feed+ #x23)       ; Feed & Select Stacker
(defconstant +cdp-ccw-write+ #x01)      ; Write Feed, Select Stacker 0
(defconstant +cdp-ccw-write-s1+ #x41)   ; Write Feed, Select Stacker 1
(defconstant +cdp-ccw-write-s2+ #x81)   ; Write Feed, Select Stacker 2

;; Common CCWs and S/370 Unit Status
(defconstant +ccw-nop+ #x03)
(defconstant +ccw-sense+ #x04)
(defconstant +ccw-sense-id+ #xE4)
(defconstant +us-ce+ #x08)
(defconstant +us-de+ #x04)
(defconstant +us-uc+ #x02)
(defconstant +us-ux+ #x01)

(defconstant +rf-unknown-ccw+ 0)

(defmacro i1403-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (ibm1403 (:include dev))
  ;; Declared register backing slots
  (subdev 0 :type u32)                  ; 0=LPR, 1=CDR, 2=CDP
  (cmd 0 :type u32)
  (count 0 :type u32)
  (ctrl 1 :type u32)                    ; bit 0: IRQ en, bit 1: 3211 mode (150 cols), bit 2: block data check, bit 3: fold
  (buf-idx 0 :type u32)
  ;; Status & sense
  (status 0 :type u8)
  (sense 0 :type u8)
  ;; Line printer state
  (line-no 1 :type u32)                 ; 1-based line on page (1..page-len)
  (page-len 66 :type u32)
  (cols 132 :type u32)
  (fcb (i1403-arr u16 144 0) :type (simple-array u16 (144))) ; 12-bit channel mask per line (bit 0=ch1 .. bit 11=ch12)
  (ucs (i1403-arr u8 240 0) :type (simple-array u8 (240)))
  ;; Printed output ring buffer (4096 bytes)
  (out-buf (i1403-arr u8 4096 0) :type (simple-array u8 (4096)))
  (out-h 0 :type u32)
  (out-n 0 :type u32)
  ;; Card reader hopper (64 cards x 80 EBCDIC cols = 5120 bytes)
  (hopper (i1403-arr u8 5120 0) :type (simple-array u8 (5120)))
  (hop-h 0 :type u32)
  (hop-n 0 :type u32)
  ;; Card punch stacker (64 cards x 80 cols = 5120 bytes + stacker tag per card)
  (stacker-buf (i1403-arr u8 5120 0) :type (simple-array u8 (5120)))
  (stacker-id (i1403-arr u8 64 0) :type (simple-array u8 (64)))
  (stk-h 0 :type u32)
  (stk-n 0 :type u32)
  (last-stacker 0 :type u8)
  ;; Channel transfer staging buffer (256 bytes)
  (buf (i1403-arr u8 256 0) :type (simple-array u8 (256))))

(defun i1403-init-default-fcb (d)
  "Standard 66-line carriage control tape: ch1 on line 1, ch12 overflow on line 60."
  (declare (type ibm1403 d))
  (dotimes (i 144) (setf (aref (ibm1403-fcb d) i) 0))
  (setf (ibm1403-page-len d) 66
        (ibm1403-line-no d) 1
        (aref (ibm1403-fcb d) 0) #x0001  ; line 1 -> channel 1 (top of form)
        (aref (ibm1403-fcb d) 59) #x0800) ; line 60 -> channel 12 (page overflow)
  nil)

(defun ibm1403-set-fcb (d line ch-mask)
  "Set 12-bit channel punch mask CH-MASK on 1-based LINE (1..144)."
  (declare (type ibm1403 d) (type u32 line ch-mask))
  (when (and (>= line 1) (<= line 144))
    (setf (aref (ibm1403-fcb d) (- line 1)) (logand ch-mask #x0FFF)))
  nil)

(defun i1403-out-push (d b)
  (declare (type ibm1403 d) (type u32 b))
  (when (< (ibm1403-out-n d) 4096)
    (let ((pos (logand (+ (ibm1403-out-h d) (ibm1403-out-n d)) 4095)))
      (declare (type u32 pos))
      (setf (aref (ibm1403-out-buf d) pos) (wrap 8 b)
            (ibm1403-out-n d) (+ (ibm1403-out-n d) 1))))
  nil)

(defun ibm1403-lpr-take-byte (d)
  "Pop next printed EBCDIC/control byte -> byte + 256, or 0 if empty."
  (declare (type ibm1403 d))
  (if (= (ibm1403-out-n d) 0)
      0
      (let* ((h (ibm1403-out-h d))
             (b (aref (ibm1403-out-buf d) h)))
        (declare (type u32 h b))
        (setf (ibm1403-out-h d) (logand (+ h 1) 4095)
              (ibm1403-out-n d) (- (ibm1403-out-n d) 1))
        (+ b 256))))

(defun ibm1403-lpr-line-no (d)
  (declare (type ibm1403 d))
  (ibm1403-line-no d))

(defun i1403-space-lines (d n)
  "Advance carriage N lines; return 1 if channel 12 overflow was sensed."
  (declare (type ibm1403 d) (type u32 n))
  (let ((ovf 0)
        (plen (max 1 (ibm1403-page-len d))))
    (declare (type u32 ovf plen))
    (dotimes (k n)
      (declare (type u32 k))
      (let ((ln (+ (ibm1403-line-no d) 1)))
        (declare (type u32 ln))
        (when (> ln plen) (setq ln 1))
        (setf (ibm1403-line-no d) ln)
        (i1403-out-push d #x15)          ; EBCDIC NL
        (when (/= (logand (aref (ibm1403-fcb d) (- ln 1)) #x0800) 0)
          (setq ovf 1))))
    ovf))

(defun i1403-skip-channel (d ch)
  "Advance carriage until channel CH (1..12) punch is reached. Returns 1 if ch12 passed."
  (declare (type ibm1403 d) (type u32 ch))
  (let* ((bit (ash 1 (- (min (max ch 1) 12) 1)))
         (plen (max 1 (ibm1403-page-len d)))
         (ovf 0))
    (declare (type u32 bit plen ovf))
    (dotimes (step plen)
      (declare (type u32 step))
      (let ((ln (+ (ibm1403-line-no d) 1)))
        (declare (type u32 ln))
        (when (> ln plen) (setq ln 1))
        (setf (ibm1403-line-no d) ln)
        (when (= ch 1)
          (when (= ln 1) (i1403-out-push d #x0C))) ; FF
        (when (/= (logand (aref (ibm1403-fcb d) (- ln 1)) #x0800) 0)
          (setq ovf 1))
        (when (/= (logand (aref (ibm1403-fcb d) (- ln 1)) bit) 0)
          (return))))
    (if (= ch 1) 0 ovf)))

(defun i1403-print-line (d count)
  (declare (type ibm1403 d) (type u32 count))
  (let ((n (min count (min (ibm1403-cols d) 256))))
    (declare (type u32 n))
    (dotimes (i n)
      (i1403-out-push d (aref (ibm1403-buf d) i))))
  nil)

;;; ---- Hollerith 12-bit <-> EBCDIC helpers (IBM 029 standard) ---------------
;;; Bit encoding: bit 11=row 12, bit 10=row 11, bit 9=row 0, bits 8..0 = rows 1..9.

(defun ibm1403-ebcdic-to-hollerith (eb)
  "Convert EBCDIC byte EB (digits 0-9, letters A-Z, space) to 12-bit Hollerith column code."
  (declare (type u32 eb))
  (let ((b (logand eb #xFF)))
    (declare (type u32 b))
    (cond
      ((= b #x40) #x000)                                        ; Space
      ((and (>= b #xF0) (<= b #xF9))                            ; Digits 0..9
       (if (= b #xF0) #x200 (ash 1 (- 9 (- b #xF0)))))
      ((and (>= b #xC1) (<= b #xC9))                            ; A..I (row 12 + 1..9)
       (logior #x800 (ash 1 (- 9 (- b #xC0)))))
      ((and (>= b #xD1) (<= b #xD9))                            ; J..R (row 11 + 1..9)
       (logior #x400 (ash 1 (- 9 (- b #xD0)))))
      ((and (>= b #xE2) (<= b #xE9))                            ; S..Z (row 0 + 2..9)
       (logior #x200 (ash 1 (- 9 (- b #xE0)))))
      (t #x000))))

(defun ibm1403-hollerith-to-ebcdic (hol)
  "Convert 12-bit Hollerith column code HOL to EBCDIC byte (digits, A-Z, space)."
  (declare (type u32 hol))
  (let* ((h (logand hol #xFFF))
         (zone (logand h #xE00))
         (digs (logand h #x1FF))
         (dnum 0))
    (declare (type u32 h zone digs dnum))
    (dotimes (k 9)
      (when (logbitp (- 8 k) digs)
        (setq dnum (+ k 1))
        (return)))
    (cond
      ((= h 0) #x40)                                            ; Space
      ((and (= zone #x200) (= dnum 0)) #xF0)                    ; '0'
      ((and (= zone 0) (> dnum 0)) (+ #xF0 dnum))               ; '1'..'9'
      ((and (= zone #x800) (> dnum 0)) (+ #xC0 dnum))           ; 'A'..'I'
      ((and (= zone #x400) (> dnum 0)) (+ #xD0 dnum))           ; 'J'..'R'
      ((and (= zone #x200) (>= dnum 2)) (+ #xE0 dnum))          ; 'S'..'Z'
      (t #x40))))

;;; ---- Card Reader / Punch deck helpers -------------------------------------

(defun ibm1403-cdr-push-card (d)
  "Push an 80-column EBCDIC card from BUF[0..79] into the card reader hopper. Returns 1 ok, 0 full."
  (declare (type ibm1403 d))
  (if (>= (ibm1403-hop-n d) 64)
      0
      (let* ((slot (logand (+ (ibm1403-hop-h d) (ibm1403-hop-n d)) 63))
             (base (* slot 80)))
        (declare (type u32 slot base))
        (dotimes (i 80)
          (setf (aref (ibm1403-hopper d) (+ base i)) (aref (ibm1403-buf d) i)))
        (setf (ibm1403-hop-n d) (+ (ibm1403-hop-n d) 1))
        1)))

(defun ibm1403-cdr-count (d)
  (declare (type ibm1403 d))
  (ibm1403-hop-n d))

(defun ibm1403-cdp-pop-card (d)
  "Pop oldest punched 80-column card into BUF[0..79]. Returns stacker+1 (1..3), or 0 if empty."
  (declare (type ibm1403 d))
  (if (= (ibm1403-stk-n d) 0)
      0
      (let* ((slot (ibm1403-stk-h d))
             (base (* slot 80))
             (stkid (aref (ibm1403-stacker-id d) slot)))
        (declare (type u32 slot base stkid))
        (dotimes (i 80)
          (setf (aref (ibm1403-buf d) i) (aref (ibm1403-stacker-buf d) (+ base i))))
        (setf (ibm1403-stk-h d) (logand (+ slot 1) 63)
              (ibm1403-stk-n d) (- (ibm1403-stk-n d) 1))
        (+ stkid 1))))

(defun ibm1403-cdp-count (d)
  (declare (type ibm1403 d))
  (ibm1403-stk-n d))

(defun ibm1403-buf-get (d idx)
  (declare (type ibm1403 d) (type u32 idx))
  (aref (ibm1403-buf d) (logand idx 255)))

(defun ibm1403-buf-set (d idx v)
  (declare (type ibm1403 d) (type u32 idx v))
  (setf (aref (ibm1403-buf d) (logand idx 255)) (wrap 8 v))
  nil)

;;; ---- Channel command execution --------------------------------------------

(defun i1403-ccw-lpr (d op count)
  (declare (type ibm1403 d) (type u32 op count))
  (let ((st (logior +us-ce+ +us-de+))
        (ovf 0))
    (declare (type u32 st ovf))
    (cond
      ((= op +ccw-nop+) (setf (ibm1403-sense d) 0))
      ((= op +ccw-sense+)
       (setf (aref (ibm1403-buf d) 0) (ibm1403-sense d)))
      ((= op +ccw-sense-id+)
       (setf (aref (ibm1403-buf d) 0) #xFF
             (aref (ibm1403-buf d) 1) #x28 (aref (ibm1403-buf d) 2) #x21 (aref (ibm1403-buf d) 3) #x01
             (aref (ibm1403-buf d) 4) #x14 (aref (ibm1403-buf d) 5) #x03 (aref (ibm1403-buf d) 6) #x02))
      ((= op +lpr-ccw-write-nosp+)
       (i1403-print-line d count))
      ((or (= op +lpr-ccw-write-sp1+) (= op +lpr-ccw-write-sp2+) (= op +lpr-ccw-write-sp3+))
       (i1403-print-line d count)
       (setq ovf (i1403-space-lines d (ash (logand op #x18) -3))))
      ((or (= op +lpr-ccw-sp1-imm+) (= op +lpr-ccw-sp2-imm+) (= op +lpr-ccw-sp3-imm+))
       (setq ovf (i1403-space-lines d (ash (logand op #x18) -3))))
      ;; Write and skip to channel 1..12: 0x89, 0x91, ..., 0xE1 (low 3 bits = 001, bits 6:3 = 1..12)
      ((and (= (logand op #x87) #x81) (<= 1 (logand (ash op -3) #x0F) 12))
       (i1403-print-line d count)
       (setq ovf (i1403-skip-channel d (logand (ash op -3) #x0F))))
      ;; Immediate skip to channel 1..12: 0x8B, 0x93, ..., 0xE3 (low 3 bits = 011, bits 6:3 = 1..12)
      ((and (= (logand op #x87) #x83) (<= 1 (logand (ash op -3) #x0F) 12))
       (setq ovf (i1403-skip-channel d (logand (ash op -3) #x0F))))
      ((= op +lpr-ccw-load-fcb+)
       (let ((n (min count 144)))
         (declare (type u32 n))
         (when (> n 0)
           (setf (ibm1403-page-len d) n)
           (dotimes (i n)
             (let ((ch (logand (aref (ibm1403-buf d) i) #x0F)))
               (declare (type u32 ch))
               (setf (aref (ibm1403-fcb d) i)
                     (if (and (>= ch 1) (<= ch 12)) (ash 1 (- ch 1)) 0)))))))
      ((or (= op +lpr-ccw-load-ucs+) (= op #xF3))
       (let ((n (min count 240)))
         (declare (type u32 n))
         (dotimes (i n)
           (setf (aref (ibm1403-ucs d) i) (aref (ibm1403-buf d) i)))))
      ((= op +lpr-ccw-fold+) (setf (ibm1403-ctrl d) (logior (ibm1403-ctrl d) 8)))
      ((= op +lpr-ccw-unfold+) (setf (ibm1403-ctrl d) (logand (ibm1403-ctrl d) #xFFFFFFF7)))
      ((= op +lpr-ccw-block-dc+) (setf (ibm1403-ctrl d) (logior (ibm1403-ctrl d) 4)))
      ((= op +lpr-ccw-unblock-dc+) (setf (ibm1403-ctrl d) (logand (ibm1403-ctrl d) #xFFFFFFFB)))
      (t
       (dev-refuse d +rf-unknown-ccw+ "ibm1403: unsupported LPR CCW " (hex op 2))
       (setf (ibm1403-sense d) #x80)
       (setq st (logior +us-ce+ +us-de+ +us-uc+))))
    (when (/= ovf 0) (setq st (logior st +us-ux+)))
    st))

(defun i1403-ccw-cdr (d op count)
  (declare (type ibm1403 d) (type u32 op count))
  (cond
    ((= op +ccw-nop+) (logior +us-ce+ +us-de+))
    ((= op +ccw-sense+)
     (setf (aref (ibm1403-buf d) 0) (ibm1403-sense d))
     (logior +us-ce+ +us-de+))
    ((or (= op +cdr-ccw-read+) (= op +cdr-ccw-read-s1+) (= op +cdr-ccw-read-s2+)
         (= op +cdr-ccw-feed+) (= op #x63) (= op #xA3))
     (setf (ibm1403-last-stacker d) (wrap 8 (ash (logand op #xC0) -6)))
     (if (= (ibm1403-hop-n d) 0)
         (progn
           (setf (ibm1403-sense d) 0)
           (logior +us-ce+ +us-de+ +us-ux+))
         (let* ((slot (ibm1403-hop-h d))
                (base (* slot 80))
                (n (min count 80)))
           (declare (type u32 slot base n))
           (when (= (logand op #x03) #x02)
             (dotimes (i n)
               (setf (aref (ibm1403-buf d) i) (aref (ibm1403-hopper d) (+ base i)))))
           (setf (ibm1403-hop-h d) (logand (+ slot 1) 63)
                 (ibm1403-hop-n d) (- (ibm1403-hop-n d) 1)
                 (ibm1403-sense d) 0)
           (logior +us-ce+ +us-de+))))
    (t
     (setf (ibm1403-sense d) #x80)
     (logior +us-ce+ +us-de+ +us-uc+))))

(defun i1403-ccw-cdp (d op count)
  (declare (type ibm1403 d) (type u32 op count))
  (cond
    ((= op +ccw-nop+) (logior +us-ce+ +us-de+))
    ((= op +ccw-sense+)
     (setf (aref (ibm1403-buf d) 0) (ibm1403-sense d))
     (logior +us-ce+ +us-de+))
    ((or (= op +cdp-ccw-write+) (= op +cdp-ccw-write-s1+) (= op +cdp-ccw-write-s2+) (= op #x09))
     (if (>= (ibm1403-stk-n d) 64)
         (progn (setf (ibm1403-sense d) #x40)
                (logior +us-ce+ +us-de+ +us-uc+))
         (let* ((slot (logand (+ (ibm1403-stk-h d) (ibm1403-stk-n d)) 63))
                (base (* slot 80))
                (stk (ash (logand op #xC0) -6))
                (n (min count 80)))
           (declare (type u32 slot base stk n))
           (dotimes (i 80)
             (setf (aref (ibm1403-stacker-buf d) (+ base i))
                   (if (< i n) (aref (ibm1403-buf d) i) #x40)))
           (setf (aref (ibm1403-stacker-id d) slot) (wrap 8 stk)
                 (ibm1403-last-stacker d) (wrap 8 stk)
                 (ibm1403-stk-n d) (+ (ibm1403-stk-n d) 1)
                 (ibm1403-sense d) 0)
           (logior +us-ce+ +us-de+))))
    (t
     (setf (ibm1403-sense d) #x80)
     (logior +us-ce+ +us-de+ +us-uc+))))

(defun ibm1403-ccw (d subdev opcode count)
  "Execute CCW OPCODE on SUBDEV (0=LPR, 1=CDR, 2=CDP) with byte COUNT. Returns S/370 unit status."
  (declare (type ibm1403 d) (type u32 subdev opcode count))
  (let* ((op (logand opcode #xFF))
         (st (cond ((= subdev +ibm1403-dev-cdr+) (i1403-ccw-cdr d op count))
                   ((= subdev +ibm1403-dev-cdp+) (i1403-ccw-cdp d op count))
                   (t (i1403-ccw-lpr d op count)))))
    (declare (type u32 op st))
    (setf (ibm1403-status d) (wrap 8 st))
    (when (logbitp 0 (ibm1403-ctrl d))
      (setf (dev-irq d) 1))
    st))

;;; ---- Declared register interface ------------------------------------------

(defun i1403-buf-pop (d)
  (declare (type ibm1403 d))
  (let* ((idx (logand (ibm1403-buf-idx d) 255))
         (b (aref (ibm1403-buf d) idx)))
    (declare (type u32 idx b))
    (setf (ibm1403-buf-idx d) (logand (+ idx 1) 255))
    b))

(defun i1403-buf-push (d v)
  (declare (type ibm1403 d) (type u32 v))
  (let ((idx (logand (ibm1403-buf-idx d) 255)))
    (declare (type u32 idx))
    (setf (aref (ibm1403-buf d) idx) (wrap 8 v)
          (ibm1403-buf-idx d) (logand (+ idx 1) 255)))
  nil)

(defun i1403-out-pop (d)
  (declare (type ibm1403 d))
  (let ((v (ibm1403-lpr-take-byte d)))
    (declare (type u32 v))
    (if (= v 0) 0 (logand v #xFF))))

(defdevice ibm1403 :size 64 :width 32 :state (ibm1403 d :declared t))

(defdevreg ibm1403 subdev   #x00 :keep #x03)
(defdevreg ibm1403 cmd      #x04 :keep #xFF
  :write ((ibm1403-ccw d (ibm1403-subdev d) v (ibm1403-count d))))
(defdevreg ibm1403 status   #x08 :access :ro :read (ibm1403-status d))
(defdevreg ibm1403 count    #x0C :keep #xFFFF)
(defdevreg ibm1403 sense    #x10 :access :ro :read (ibm1403-sense d))
(defdevreg ibm1403 line-no  #x14 :access :ro :read (ibm1403-line-no d))
(defdevreg ibm1403 page-len #x18 :access :ro :read (ibm1403-page-len d))
(defdevreg ibm1403 stacker  #x1C :access :ro :read (ibm1403-last-stacker d))
(defdevreg ibm1403 counts   #x20 :access :ro
  :read (logior (ibm1403-hop-n d) (ash (ibm1403-stk-n d) 8) (ash (ibm1403-out-n d) 16)))
(defdevreg ibm1403 out-byte #x24 :access :ro :read (i1403-out-pop d) :read-acts t)
(defdevreg ibm1403 ctrl     #x28 :reset 1 :keep #x0F
  :write ((setf (ibm1403-cols d) (if (logbitp 1 v) 150 132))
          (when (not (logbitp 0 v)) (setf (dev-irq d) 0))))
(defdevreg ibm1403 buf-idx  #x2C :keep #xFF)
(defdevreg ibm1403 buf-in   #x30 :access :ro :read (i1403-buf-pop d) :read-acts t)
(defdevreg ibm1403 buf-out  #x30 :access :wo :keep 0 :write ((i1403-buf-push d v)))

(define-device-access ibm1403)

(defun ibm1403-reset (d)
  (declare (type ibm1403 d))
  (dev-reset d)
  (ibm1403-registers-reset d)
  (setf (ibm1403-status d) 0 (ibm1403-sense d) 0 (ibm1403-cols d) 132
        (ibm1403-out-h d) 0 (ibm1403-out-n d) 0
        (ibm1403-hop-h d) 0 (ibm1403-hop-n d) 0
        (ibm1403-stk-h d) 0 (ibm1403-stk-n d) 0
        (ibm1403-last-stacker d) 0)
  (i1403-init-default-fcb d)
  nil)

(defun ibm1403-tick (d cycles)
  (declare (type ibm1403 d) (type u32 cycles))
  (declare (ignore d cycles))
  nil)

(defun ibm1403-irq-p (d)
  (declare (type ibm1403 d))
  (if (/= (dev-irq d) 0) 1 0))
