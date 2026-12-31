;;;; i8254.lisp - an 8254 programmable interval timer: three 16-bit counters, their modes, latches and outputs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [8254] (the 82C54 datasheet): four addresses (A1:A0 0-2 the
;;;; counters, 3 the control word); a control word selects a counter, its
;;;; read/write format (LSB, MSB, LSB then MSB) and its mode, or latches a
;;;; count (counter latch) or counts and status (read-back). The input
;;;; clock is 1.193182 MHz on a PC ([ICH9] 5.8 *unverified*).
;;;;
;;;; Time is the machine's: each call takes NOW, the input clock's ticks
;;;; since power-on, and the counters are read from it, not stepped. A
;;;; count starts on the tick its last byte is written. The modes:
;;;;
;;;;   0  interrupt on terminal count: OUT low, high once the count passes
;;;;   2  rate generator: OUT high, low for one tick at the end of each period
;;;;   3  square wave: OUT high for the first half of each period, low for
;;;;      the second
;;;;   1  one-shot: OUT low from GATE's rise until the count passes
;;;;   4  software strobe: as 0 for the count; OUT is not modelled low
;;;;   5  hardware strobe: as 4, from GATE's rise
;;;;
;;;; GATE holds the count while low (a PC's counter 2, port 61h): modes 2 and
;;;; 3 start their period again when it rises, 0 and 4 go on. A counter
;;;; counts in binary or in four decades of BCD.

(in-package :dev.timer.i8254)

(defconstant +i8254-hz+ 1193182)

(defmacro ch-array (type init) `(make-array 3 :element-type ',type :initial-element ,init))

(defstruct (i8254 (:include dev) (:conc-name i8254-))
  (mode (ch-array u8 0) :type (simple-array u8 (3)))
  (rw (ch-array u8 3) :type (simple-array u8 (3)))           ; 1 LSB, 2 MSB, 3 LSB then MSB
  (count (ch-array u32 65536) :type (simple-array u32 (3)))  ; the period (0 written is 65536)
  (start (ch-array u64 0) :type (simple-array u64 (3)))      ; the tick the count began
  (armed (ch-array u8 0) :type (simple-array u8 (3)))        ; 1: a count was written and is running
  (gate (ch-array u8 1) :type (simple-array u8 (3)))
  (wlow (ch-array u8 0) :type (simple-array u8 (3)))         ; the LSB written, waiting for the MSB
  (wnext (ch-array u8 0) :type (simple-array u8 (3)))        ; 1: the next write is the MSB
  (rnext (ch-array u8 0) :type (simple-array u8 (3)))        ; 1: the next read is the MSB
  (latched (ch-array u8 0) :type (simple-array u8 (3)))
  (latch (ch-array u32 0) :type (simple-array u32 (3)))
  (slatched (ch-array u8 0) :type (simple-array u8 (3)))
  (status (ch-array u8 0) :type (simple-array u8 (3)))
  (bcd (ch-array u8 0) :type (simple-array u8 (3)))
  (held (ch-array u64 0) :type (simple-array u64 (3)))       ; what had elapsed when GATE fell
  (seen (ch-array u64 0) :type (simple-array u64 (3))))     ; OUT's rising edges taken by I8254-EDGES

(defun i8254-reset (p)
  (declare (type i8254 p))
  (dotimes (c 3)
    (setf (aref (i8254-mode p) c) 0 (aref (i8254-rw p) c) 3 (aref (i8254-count p) c) 65536
          (aref (i8254-start p) c) 0 (aref (i8254-armed p) c) 0 (aref (i8254-gate p) c) (if (= c 2) 0 1)
          (aref (i8254-wnext p) c) 0 (aref (i8254-rnext p) c) 0 (aref (i8254-latched p) c) 0
          (aref (i8254-slatched p) c) 0 (aref (i8254-seen p) c) 0
          (aref (i8254-bcd p) c) 0 (aref (i8254-held p) c) 0))
  nil)

(defun triggered-p (m)
  "does mode M start at GATE's rise, and run whatever GATE does then?"
  (declare (type u32 m))
  (or (= m 1) (= m 5)))

(defun from-bcd (n)
  (declare (type u32 n))
  (+ (logand n 15) (* 10 (ldb (byte 4 4) n)) (* 100 (ldb (byte 4 8) n)) (* 1000 (ldb (byte 4 12) n))))
(defun to-bcd (n)
  (declare (type u32 n))
  (logior (mod n 10) (ash (mod (floor n 10) 10) 4) (ash (mod (floor n 100) 10) 8) (ash (mod (floor n 1000) 10) 12)))

(defun elapsed (p c now)
  "the ticks counter C counted; GATE low holds them"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (when (and (= (aref (i8254-gate p) c) 0) (not (triggered-p (aref (i8254-mode p) c))))
    (return-from elapsed (aref (i8254-held p) c)))
  (if (> now (aref (i8254-start p) c)) (- now (aref (i8254-start p) c)) 0))

(defun value (p c now)
  "counter C's count at NOW"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (let ((n (aref (i8254-count p) c)) (e (elapsed p c now)))
    (declare (type u32 n) (type u64 e))
    (cond ((/= (aref (i8254-armed p) c) 1) (logand n #xFFFF))
          ((and (= (aref (i8254-bcd p) c) 1) (/= (aref (i8254-mode p) c) 2) (/= (aref (i8254-mode p) c) 3))
           (mod (- (+ n 10000) (mod e 10000)) 10000))
          ((and (/= (aref (i8254-mode p) c) 2) (/= (aref (i8254-mode p) c) 3)) (logand (- n (logand e #xFFFF)) #xFFFF))
          ((= (aref (i8254-mode p) c) 3)
           ;; it counts down by 2 through each half period
           (let ((h (mod e (max 1 (ash n -1)))))
             (logand (- n (* 2 h)) #xFFFE)))
          (t (logand (- n (mod e n)) #xFFFF)))))

(defun count-word (p c now)
  "counter C's count as the program reads it"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (if (= (aref (i8254-bcd p) c) 1) (to-bcd (mod (value p c now) 10000)) (value p c now)))

(defun i8254-out (p c now)
  "counter C's OUT at NOW (0, 1)"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (let ((n (aref (i8254-count p) c)) (e (elapsed p c now)) (m (aref (i8254-mode p) c)))
    (declare (type u32 n m) (type u64 e))
    (cond ((/= (aref (i8254-armed p) c) 1) (if (= m 0) 0 1))
          ((or (= m 0) (= m 1)) (if (>= e n) 1 0))
          ((or (= m 4) (= m 5)) 1)
          ((= (aref (i8254-gate p) c) 0) 1)
          ((= m 2) (if (= (mod e n) (- n 1)) 0 1))
          ((= m 3) (if (< (mod e n) (ceiling n 2)) 1 0))
          (t 1))))

(defun edges-to (p c now)
  "OUT's rising edges from the count's start to NOW"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (let ((n (aref (i8254-count p) c)) (e (elapsed p c now)) (m (aref (i8254-mode p) c)))
    (declare (type u32 n m) (type u64 e))
    (cond ((/= (aref (i8254-armed p) c) 1) 0)
          ((or (= m 0) (= m 1)) (if (>= e n) 1 0))
          ((or (= m 2) (= m 3)) (if (= (aref (i8254-gate p) c) 0) 0 (floor e n)))
          (t 0))))

(defun i8254-edges (p c now)
  "OUT's rising edges of counter C since the last call (an edge-triggered interrupt line counts them)"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (let ((k (edges-to p c now)))
    (declare (type u64 k))
    (if (> k (aref (i8254-seen p) c))
        (prog1 (- k (aref (i8254-seen p) c)) (setf (aref (i8254-seen p) c) k))
        0)))

(defun i8254-next-edge (p c now)
  "the ticks from NOW to counter C's next rising edge of OUT, or #xFFFFFFFF when none is due"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (let ((n (aref (i8254-count p) c)) (e (elapsed p c now)) (m (aref (i8254-mode p) c)))
    (declare (type u32 n m) (type u64 e))
    (cond ((/= (aref (i8254-armed p) c) 1) #xFFFFFFFF)
          ((and (= m 0) (= (aref (i8254-gate p) c) 0)) #xFFFFFFFF)
          ((or (= m 0) (= m 1)) (if (or (>= e n) (> (aref (i8254-seen p) c) 0)) #xFFFFFFFF (- n e)))
          ((and (or (= m 2) (= m 3)) (= (aref (i8254-gate p) c) 1)) (- n (mod e n)))
          (t #xFFFFFFFF))))

(defun i8254-set-gate (p c level now)
  "counter C's GATE at LEVEL from NOW"
  (declare (type i8254 p) (type u32 c level) (type u64 now))
  (when (and (= level 1) (= (aref (i8254-gate p) c) 0))
    (let ((m (aref (i8254-mode p) c)))
      (declare (type u32 m))
      (cond ((or (= m 2) (= m 3))
             (setf (aref (i8254-start p) c) now (aref (i8254-seen p) c) 0))
            ((triggered-p m)
             (when (/= (aref (i8254-armed p) c) 0)
               (setf (aref (i8254-start p) c) now (aref (i8254-armed p) c) 1 (aref (i8254-seen p) c) 0)))
            (t (setf (aref (i8254-start p) c) (- now (min now (aref (i8254-held p) c))))))))
  (when (and (= level 0) (= (aref (i8254-gate p) c) 1))
    (setf (aref (i8254-held p) c) (elapsed p c now)))
  (setf (aref (i8254-gate p) c) level)
  nil)

(defun status-byte (p c now)
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (logior (ash (i8254-out p c now) 7) (ash (aref (i8254-rw p) c) 4) (ash (aref (i8254-mode p) c) 1) (aref (i8254-bcd p) c)))

(defun latch-count (p c now)
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (when (= (aref (i8254-latched p) c) 0)
    (setf (aref (i8254-latched p) c) 1 (aref (i8254-latch p) c) (count-word p c now) (aref (i8254-rnext p) c) 0))
  nil)

(defun control-write (p v now)
  "a control word: it latches, reads back, or sets a counter's format and mode"
  (declare (type i8254 p) (type u32 v) (type u64 now))
  (let ((c (ash v -6)))
    (declare (type u32 c))
    (cond
      ((= c 3)
       ;; read-back: bit 5 clear latches the counts, bit 4 clear the status, of the counters in bits 3:1
       (dotimes (k 3)
         (when (logbitp (+ k 1) v)
           (unless (logbitp 5 v) (latch-count p k now))
           (unless (logbitp 4 v)
             (setf (aref (i8254-slatched p) k) 1 (aref (i8254-status p) k) (status-byte p k now))))))
      ((= (logand v #x30) 0) (latch-count p c now))
      (t
       (let ((m (logand (ash v -1) 7)))
         (declare (type u32 m))
         (when (> m 5) (setq m (- m 4)))           ; 6 and 7 are 2 and 3
         ;; the counting element keeps what it had until a count is written
         (let ((left (value p c now)))
           (declare (type u32 left))
           (setf (aref (i8254-count p) c) (if (= left 0) 65536 left)))
         (setf (aref (i8254-bcd p) c) (logand v 1) (aref (i8254-held p) c) 0
               (aref (i8254-mode p) c) m (aref (i8254-rw p) c) (logand (ash v -4) 3)
               (aref (i8254-armed p) c) 0 (aref (i8254-wnext p) c) 0 (aref (i8254-rnext p) c) 0
               (aref (i8254-latched p) c) 0 (aref (i8254-seen p) c) 0)))))
  nil)

(defun counter-write (p c v now)
  "a byte of counter C's count, in the order its format says; the last one starts the count"
  (declare (type i8254 p) (type u32 c v) (type u64 now))
  (let ((rw (aref (i8254-rw p) c)) (done 0) (n 0))
    (declare (type u32 rw done n))
    (cond ((= rw 1) (setq n (logand v #xFF) done 1))
          ((= rw 2) (setq n (ash (logand v #xFF) 8) done 1))
          ((= (aref (i8254-wnext p) c) 0) (setf (aref (i8254-wlow p) c) v (aref (i8254-wnext p) c) 1))
          (t (setq n (logior (aref (i8254-wlow p) c) (ash (logand v #xFF) 8)) done 1)
             (setf (aref (i8254-wnext p) c) 0)))
    (when (= done 1)
      (setf (aref (i8254-count p) c) (cond ((= (aref (i8254-bcd p) c) 1) (if (= n 0) 10000 (from-bcd n)))
                                           ((= n 0) 65536)
                                           (t n)))
      ;; modes 1 and 5 take the count at GATE's rise: armed 2 until then
      (if (triggered-p (aref (i8254-mode p) c))
          (when (= (aref (i8254-armed p) c) 0) (setf (aref (i8254-armed p) c) 2))
          (setf (aref (i8254-start p) c) now (aref (i8254-armed p) c) 1 (aref (i8254-held p) c) 0
                (aref (i8254-seen p) c) 0))))
  nil)

(defun counter-read (p c now)
  "counter C's read: a latched status first, else a byte of the latched or running count"
  (declare (type i8254 p) (type u32 c) (type u64 now))
  (if (= (aref (i8254-slatched p) c) 1)
      (progn (setf (aref (i8254-slatched p) c) 0) (aref (i8254-status p) c))
      (let* ((v (if (= (aref (i8254-latched p) c) 1) (aref (i8254-latch p) c) (count-word p c now)))
             (rw (aref (i8254-rw p) c)) (msb 0))
        (declare (type u32 v rw msb))
        (cond ((= rw 1) (setq msb 0))
              ((= rw 2) (setq msb 1))
              (t (setq msb (aref (i8254-rnext p) c))
                 (setf (aref (i8254-rnext p) c) (- 1 msb))))
        (when (or (/= rw 3) (= msb 1)) (setf (aref (i8254-latched p) c) 0))
        (if (= msb 1) (ldb (byte 8 8) v) (ldb (byte 8 0) v)))))

;; 0-2 the counters' bytes, 3 the control word, which does not read
(defdevice i8254-ports :size 4 :width 8 :state (i8254 p :declared t) :with ((now u64)) :rest #xFF)
(defdevreg i8254-ports counter (0 :count 3) :keep 0 :read-acts t :moves t :read (counter-read p i now)
  :write ((counter-write p i v now)))
(defdevreg i8254-ports control 3 :access :wo :keep 0 :write ((control-write p v now)))
(define-device-access i8254-ports :read i8254-ports-read :write i8254-ports-write)

(defun i8254-write (p a v now)
  "a write of V at address A (0-3) at NOW"
  (declare (type i8254 p) (type u32 a v) (type u64 now))
  (i8254-ports-write p now a (logand v #xFF))
  nil)

(defun i8254-read (p a now)
  "a read at address A (0-3) at NOW"
  (declare (type i8254 p) (type u32 a) (type u64 now))
  (i8254-ports-read p now a))
