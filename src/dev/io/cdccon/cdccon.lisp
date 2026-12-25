;;;; cdccon.lisp - CDC DD60 / 6602 / 6612 dual-CRT console & CDC 405/415/512/580 channel peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] and Control Data 6000 / Cyber 170 DD60 Display
;;;; Console, 405 Card Reader, 415 Card Punch, and 512/580 Line Printer
;;;; Reference Manuals *(unverified: function codes from memory)*.
;;;;
;;;; Display list entry encoding (u32):
;;;;   bits  5:0  6-bit CDC Display Code character (0 for dot mode)
;;;;   bit   6    1 = character plot, 0 = dot plot
;;;;   bits 15:7  9-bit X coordinate (0..511)
;;;;   bits 24:16 9-bit Y coordinate (0..511)
;;;;   bits 26:25 character size (0=small, 1=medium, 2=large)
;;;;   bit  27    CRT select (0=left, 1=right)

(in-package :dev.io.cdccon)

(defconstant +cdccon-dev-crt+ 0)
(defconstant +cdccon-dev-cdr+ 1)
(defconstant +cdccon-dev-cdp+ 2)
(defconstant +cdccon-dev-lpt+ 3)

;; DD60 / 6602 / 6612 12-bit channel function codes (octal)
(defconstant +dd60-fn-left+ #o7000)
(defconstant +dd60-fn-right+ #o7001)
(defconstant +dd60-fn-small+ #o7002)
(defconstant +dd60-fn-med+ #o7003)
(defconstant +dd60-fn-large+ #o7004)
(defconstant +dd60-fn-dot+ #o7010)
(defconstant +dd60-fn-char+ #o7020)
(defconstant +dd60-fn-kbd+ #o7040)

;; Card reader / punch / line printer function codes (octal)
(defconstant +cdc405-fn-read+ #o4000)
(defconstant +cdc415-fn-punch+ #o4100)
(defconstant +cdc512-fn-print+ #o5000)
(defconstant +cdc512-fn-space+ #o5100)

(defmacro ccon-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (cdccon (:include dev))
  ;; Declared register backing slots
  (subdev 0 :type u32)                  ; 0=DD60 CRT, 1=405 CDR, 2=415 CDP, 3=512/580 LPT
  (func-reg 0 :type u32)
  (ctrl 1 :type u32)                    ; bit 0: IRQ enable
  (draw-idx 0 :type u32)
  ;; DD60 dual-CRT state
  (crt-sel 0 :type u8)                  ; 0=left, 1=right
  (char-size 0 :type u8)                ; 0=small, 1=medium, 2=large
  (plot-mode 1 :type u8)                ; 0=dot, 1=char
  (cur-x 0 :type u16)
  (cur-y 0 :type u16)
  (draw-list (ccon-arr u32 1024 0) :type (simple-array u32 (1024)))
  (draw-cnt 0 :type u32)
  ;; Operator keyboard 6-bit display code FIFO (64 entries)
  (kbd (ccon-arr u8 64 0) :type (simple-array u8 (64)))
  (kbd-h 0 :type u32)
  (kbd-n 0 :type u32)
  ;; 405 Card Reader (16 cards x 80 cols of 12-bit columns = 1280 u16)
  (cdr-buf (ccon-arr u16 1280 0) :type (simple-array u16 (1280)))
  (cdr-h 0 :type u32)
  (cdr-n 0 :type u32)
  (cdr-col 0 :type u32)
  (cdr-active 0 :type u8)
  ;; 415 Card Punch (16 cards x 80 cols = 1280 u16)
  (cdp-buf (ccon-arr u16 1280 0) :type (simple-array u16 (1280)))
  (cdp-h 0 :type u32)
  (cdp-n 0 :type u32)
  (cdp-col 0 :type u32)
  (cdp-active 0 :type u8)
  ;; 512 / 580 Line Printer (2048-byte 6-bit display-code output FIFO)
  (lpt-buf (ccon-arr u8 2048 0) :type (simple-array u8 (2048)))
  (lpt-h 0 :type u32)
  (lpt-n 0 :type u32)
  (lpt-col 0 :type u32)
  (lpt-active 0 :type u8))

(defun ccon-emit-draw (d is-char ch6)
  (declare (type cdccon d) (type u32 is-char ch6))
  (let ((n (cdccon-draw-cnt d)))
    (declare (type u32 n))
    (when (< n 1024)
      (let ((entry (logior (logand ch6 #x3F)
                           (ash (logand is-char 1) 6)
                           (ash (logand (cdccon-cur-x d) #x1FF) 7)
                           (ash (logand (cdccon-cur-y d) #x1FF) 16)
                           (ash (logand (cdccon-char-size d) 3) 25)
                           (ash (logand (cdccon-crt-sel d) 1) 27))))
        (declare (type u32 entry))
        (setf (aref (cdccon-draw-list d) n) entry
              (cdccon-draw-cnt d) (+ n 1)))))
  nil)

(defun ccon-lpt-push (d b)
  (declare (type cdccon d) (type u32 b))
  (when (< (cdccon-lpt-n d) 2048)
    (let ((pos (logand (+ (cdccon-lpt-h d) (cdccon-lpt-n d)) 2047)))
      (declare (type u32 pos))
      (setf (aref (cdccon-lpt-buf d) pos) (wrap 8 b)
            (cdccon-lpt-n d) (+ (cdccon-lpt-n d) 1))))
  nil)

(defun cdccon-key-push (d dc6)
  "Push 6-bit CDC Display Code keystroke into DD60 keyboard FIFO."
  (declare (type cdccon d) (type u32 dc6))
  (if (>= (cdccon-kbd-n d) 64)
      0
      (let ((pos (logand (+ (cdccon-kbd-h d) (cdccon-kbd-n d)) 63)))
        (declare (type u32 pos))
        (setf (aref (cdccon-kbd d) pos) (wrap 8 (logand dc6 #x3F))
              (cdccon-kbd-n d) (+ (cdccon-kbd-n d) 1))
        (when (logbitp 0 (cdccon-ctrl d))
          (setf (dev-irq d) 1))
        1)))

(defun cdccon-draw-count (d)
  (declare (type cdccon d))
  (cdccon-draw-cnt d))

(defun cdccon-draw-get (d idx)
  (declare (type cdccon d) (type u32 idx))
  (if (< idx 1024) (aref (cdccon-draw-list d) idx) 0))

(defun cdccon-draw-clear (d)
  (declare (type cdccon d))
  (setf (cdccon-draw-cnt d) 0)
  nil)

(defun cdccon-card-push (d col-arr)
  "Push an 80-column 12-bit card array into the CDC 405 reader hopper. Returns 1 ok, 0 full."
  (declare (type cdccon d) (type (simple-array u16 (80)) col-arr))
  (if (>= (cdccon-cdr-n d) 16)
      0
      (let* ((slot (logand (+ (cdccon-cdr-h d) (cdccon-cdr-n d)) 15))
             (base (* slot 80)))
        (declare (type u32 slot base))
        (dotimes (i 80)
          (setf (aref (cdccon-cdr-buf d) (+ base i)) (logand (aref col-arr i) #xFFF)))
        (setf (cdccon-cdr-n d) (+ (cdccon-cdr-n d) 1))
        1)))

(defun cdccon-card-pop (d col-arr)
  "Pop oldest punched 80-column card from CDC 415 stacker into COL-ARR. Returns 1 ok, 0 empty."
  (declare (type cdccon d) (type (simple-array u16 (80)) col-arr))
  (if (= (cdccon-cdp-n d) 0)
      0
      (let* ((slot (cdccon-cdp-h d))
             (base (* slot 80)))
        (declare (type u32 slot base))
        (dotimes (i 80)
          (setf (aref col-arr i) (aref (cdccon-cdp-buf d) (+ base i))))
        (setf (cdccon-cdp-h d) (logand (+ slot 1) 15)
              (cdccon-cdp-n d) (- (cdccon-cdp-n d) 1))
        1)))

(defun cdccon-lpt-take (d)
  "Pop next byte from CDC 512/580 line printer output FIFO -> byte + 256, or 0 if empty."
  (declare (type cdccon d))
  (if (= (cdccon-lpt-n d) 0)
      0
      (let* ((h (cdccon-lpt-h d))
             (b (aref (cdccon-lpt-buf d) h)))
        (declare (type u32 h b))
        (setf (cdccon-lpt-h d) (logand (+ h 1) 2047)
              (cdccon-lpt-n d) (- (cdccon-lpt-n d) 1))
        (+ b 256))))

;;; ---- 12-bit PPU channel interface -----------------------------------------

(defun cdccon-func (d fword)
  "Process 12-bit function word FWORD for DD60 CRT, 405 CDR, 415 CDP, or 512/580 LPT."
  (declare (type cdccon d) (type u32 fword))
  (let ((fw (logand fword #xFFF)))
    (declare (type u32 fw))
    (setf (cdccon-func-reg d) fw)
    (cond
      ;; DD60 X coordinate: 6000..6777 octal
      ((= (logand fw #o7000) #o6000)
       (setf (cdccon-subdev d) +cdccon-dev-crt+
             (cdccon-cur-x d) (wrap 16 (logand fw #x1FF))))
      ;; DD60 control / Y coordinate: 7000..7777 octal
      ((= fw +dd60-fn-left+)  (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-crt-sel d) 0))
      ((= fw +dd60-fn-right+) (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-crt-sel d) 1))
      ((= fw +dd60-fn-small+) (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-char-size d) 0))
      ((= fw +dd60-fn-med+)   (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-char-size d) 1))
      ((= fw +dd60-fn-large+) (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-char-size d) 2))
      ((= fw +dd60-fn-dot+)   (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-plot-mode d) 0))
      ((= fw +dd60-fn-char+)  (setf (cdccon-subdev d) +cdccon-dev-crt+ (cdccon-plot-mode d) 1))
      ((= fw +dd60-fn-kbd+)   (setf (cdccon-subdev d) +cdccon-dev-crt+))
      ((= (logand fw #o7000) #o7000)
       (setf (cdccon-subdev d) +cdccon-dev-crt+
             (cdccon-cur-y d) (wrap 16 (logand fw #x1FF))))
      ;; 405 Card Reader
      ((= (logand fw #o7700) +cdc405-fn-read+)
       (setf (cdccon-subdev d) +cdccon-dev-cdr+
             (cdccon-cdr-col d) 0
             (cdccon-cdr-active d) (if (> (cdccon-cdr-n d) 0) 1 0)))
      ;; 415 Card Punch
      ((= (logand fw #o7700) +cdc415-fn-punch+)
       (setf (cdccon-subdev d) +cdccon-dev-cdp+
             (cdccon-cdp-col d) 0
             (cdccon-cdp-active d) (if (< (cdccon-cdp-n d) 16) 1 0)))
      ;; 512 / 580 Line Printer
      ((= (logand fw #o7700) +cdc512-fn-print+)
       (setf (cdccon-subdev d) +cdccon-dev-lpt+
             (cdccon-lpt-col d) 0
             (cdccon-lpt-active d) 1))
      ((= (logand fw #o7700) +cdc512-fn-space+)
       (setf (cdccon-subdev d) +cdccon-dev-lpt+)
       (ccon-lpt-push d #x80))))        ; newline marker
  nil)

(defun cdccon-in12 (d)
  "Read 12-bit word from selected CDC console/unit-record peripheral."
  (declare (type cdccon d))
  (let ((sd (cdccon-subdev d)))
    (declare (type u32 sd))
    (cond
      ((= sd +cdccon-dev-crt+)
       ;; Return next 6-bit keyboard character (or 0 if none)
       (if (= (cdccon-kbd-n d) 0)
           0
           (let* ((h (cdccon-kbd-h d))
                  (ch (aref (cdccon-kbd d) h)))
             (declare (type u32 h ch))
             (setf (cdccon-kbd-h d) (logand (+ h 1) 63)
                   (cdccon-kbd-n d) (- (cdccon-kbd-n d) 1))
             (when (= (cdccon-kbd-n d) 0) (setf (dev-irq d) 0))
             ch)))
      ((= sd +cdccon-dev-cdr+)
       (if (or (= (cdccon-cdr-active d) 0) (= (cdccon-cdr-n d) 0))
           0
           (let* ((slot (cdccon-cdr-h d))
                  (col (cdccon-cdr-col d))
                  (w (aref (cdccon-cdr-buf d) (+ (* slot 80) col))))
             (declare (type u32 slot col w))
             (if (< (+ col 1) 80)
                 (setf (cdccon-cdr-col d) (+ col 1))
                 (setf (cdccon-cdr-col d) 0
                       (cdccon-cdr-active d) 0
                       (cdccon-cdr-h d) (logand (+ slot 1) 15)
                       (cdccon-cdr-n d) (- (cdccon-cdr-n d) 1)))
             (logand w #xFFF))))
      (t 0))))

(defun cdccon-out12 (d word12)
  "Write 12-bit word to selected CDC peripheral (DD60 plot, 415 punch, or 512/580 print)."
  (declare (type cdccon d) (type u32 word12))
  (let ((sd (cdccon-subdev d))
        (w (logand word12 #xFFF)))
    (declare (type u32 sd w))
    (cond
      ((= sd +cdccon-dev-crt+)
       (if (= (cdccon-plot-mode d) 0)
           ;; Dot mode: word carries 9-bit X coordinate, plot dot at (X, Y)
           (progn
             (setf (cdccon-cur-x d) (wrap 16 (logand w #x1FF)))
             (ccon-emit-draw d 0 0))
           ;; Character mode: two 6-bit CDC Display Code characters per 12-bit word
           (let ((c1 (logand (ash w -6) #x3F))
                 (c2 (logand w #x3F))
                 (step (cond ((= (cdccon-char-size d) 2) 16)
                             ((= (cdccon-char-size d) 1) 12)
                             (t 8))))
             (declare (type u32 c1 c2 step))
             (ccon-emit-draw d 1 c1)
             (setf (cdccon-cur-x d) (wrap 16 (logand (+ (cdccon-cur-x d) step) #x1FF)))
             (ccon-emit-draw d 1 c2)
             (setf (cdccon-cur-x d) (wrap 16 (logand (+ (cdccon-cur-x d) step) #x1FF))))))
      ((= sd +cdccon-dev-cdp+)
       (when (and (/= (cdccon-cdp-active d) 0) (< (cdccon-cdp-n d) 16))
         (let* ((slot (logand (+ (cdccon-cdp-h d) (cdccon-cdp-n d)) 15))
                (col (cdccon-cdp-col d)))
           (declare (type u32 slot col))
           (setf (aref (cdccon-cdp-buf d) (+ (* slot 80) col)) (wrap 16 w))
           (if (< (+ col 1) 80)
               (setf (cdccon-cdp-col d) (+ col 1))
               (setf (cdccon-cdp-col d) 0
                     (cdccon-cdp-active d) 0
                     (cdccon-cdp-n d) (+ (cdccon-cdp-n d) 1))))))
      ((= sd +cdccon-dev-lpt+)
       (when (/= (cdccon-lpt-active d) 0)
         (let ((c1 (logand (ash w -6) #x3F))
               (c2 (logand w #x3F)))
           (declare (type u32 c1 c2))
           (when (< (cdccon-lpt-col d) 136)
             (ccon-lpt-push d c1)
             (setf (cdccon-lpt-col d) (+ (cdccon-lpt-col d) 1)))
           (when (< (cdccon-lpt-col d) 136)
             (ccon-lpt-push d c2)
             (setf (cdccon-lpt-col d) (+ (cdccon-lpt-col d) 1)))
           (when (>= (cdccon-lpt-col d) 136)
             (ccon-lpt-push d #x80)
             (setf (cdccon-lpt-col d) 0 (cdccon-lpt-active d) 0)))))))
  nil)

;;; ---- Declared register interface ------------------------------------------

(defdevice cdccon :size 64 :width 32 :state (cdccon d :declared t))

(defdevreg cdccon subdev   #x00 :keep #x03)
(defdevreg cdccon func-reg #x04 :keep #xFFF :write ((cdccon-func d v)))
(defdevreg cdccon data-in  #x08 :access :ro :read (cdccon-in12 d) :read-acts t)
(defdevreg cdccon data-out #x08 :access :wo :keep 0 :write ((cdccon-out12 d v)))
(defdevreg cdccon status   #x0C :access :ro
  :read (logior (if (> (cdccon-kbd-n d) 0) 1 0)
                (if (> (cdccon-cdr-n d) 0) 2 0)
                (if (< (cdccon-cdp-n d) 16) 4 0)
                (if (< (cdccon-lpt-n d) 2048) 8 0)
                (ash (cdccon-crt-sel d) 4)
                (ash (cdccon-char-size d) 5)))
(defdevreg cdccon xy       #x10 :access :ro :read (logior (cdccon-cur-x d) (ash (cdccon-cur-y d) 16)))
(defdevreg cdccon draw-n   #x14 :access :ro :read (cdccon-draw-cnt d))
(defdevreg cdccon draw-idx #x18 :keep #x3FF)
(defdevreg cdccon draw-dat #x1C :access :ro :read (cdccon-draw-get d (cdccon-draw-idx d)))
(defdevreg cdccon draw-clr #x20 :access :wo :keep 0 :write ((cdccon-draw-clear d)))
(defdevreg cdccon ctrl     #x24 :reset 1 :keep #x01
  :write ((when (not (logbitp 0 v)) (setf (dev-irq d) 0))))
(defdevreg cdccon queues   #x28 :access :ro
  :read (logior (cdccon-kbd-n d)
                (ash (cdccon-cdr-n d) 8)
                (ash (cdccon-cdp-n d) 16)
                (ash (logand (cdccon-lpt-n d) #xFF) 24)))

(define-device-access cdccon)

(defun cdccon-reset (d)
  (declare (type cdccon d))
  (dev-reset d)
  (cdccon-registers-reset d)
  (setf (cdccon-crt-sel d) 0 (cdccon-char-size d) 0 (cdccon-plot-mode d) 1
        (cdccon-cur-x d) 0 (cdccon-cur-y d) 0 (cdccon-draw-cnt d) 0
        (cdccon-kbd-h d) 0 (cdccon-kbd-n d) 0
        (cdccon-cdr-h d) 0 (cdccon-cdr-n d) 0 (cdccon-cdr-col d) 0 (cdccon-cdr-active d) 0
        (cdccon-cdp-h d) 0 (cdccon-cdp-n d) 0 (cdccon-cdp-col d) 0 (cdccon-cdp-active d) 0
        (cdccon-lpt-h d) 0 (cdccon-lpt-n d) 0 (cdccon-lpt-col d) 0 (cdccon-lpt-active d) 0)
  nil)

(defun cdccon-tick (d cycles)
  (declare (type cdccon d) (type u32 cycles))
  (declare (ignore cycles))
  (when (and (> (cdccon-kbd-n d) 0) (logbitp 0 (cdccon-ctrl d)))
    (setf (dev-irq d) 1))
  nil)

(defun cdccon-irq-p (d)
  (declare (type cdccon d))
  (if (/= (dev-irq d) 0) 1 0))
