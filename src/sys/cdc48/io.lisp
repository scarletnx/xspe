;;;; io.lisp - the 1604 and 3000 series' core, console, equipment and six buffered channels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The four equipment hooks of src/isa/cdc48/io.lisp (XSPE_CDC48_IO OFF), in octal:
;;;;   cdc48-exf-select (cpu code), EXF 0:
;;;;       0010 .. 0034    select the equipment with that code (*EQUIPMENT*)
;;;;       0040 .. 0047    the channels' completion interrupt mask
;;;;     with bank registers or pages (the 3600, the 3300):
;;;;       0050 .. 0057    the operand bank register OB
;;;;       0060 .. 0067    the instruction bank register IB
;;;;       0100            storage protect on, its bounds two core addresses: A's bits 35-18 and 17-0, or with 24-bit
;;;;                       words A and Q
;;;;       0101            storage protect off, the bounds or page fault cleared
;;;;     with pages (the 3300's Page Index File):
;;;;       0120 .. 0137    entry 0 to 15 from A: bits 6-0 the 2K frame, bit 7 read only, bit 8 present
;;;;       0140, 0141      relocation on, off
;;;;   cdc48-exf-sense (cpu code), EXF 7:
;;;;       0150, 0151      the bounds or page fault set, clear (with 0100)
;;;;       0201 .. 0206    channel C's transfer is complete (1 once: the latch is cleared)
;;;;       0210            the typewriter is ready (always)
;;;;       0220, 0234      bytes are left for the reader (*EQUIPMENT*'s :READY)
;;;;   cdc48-transfer (cpu kind m n):
;;;;       1 to 6: start channel KIND (odd input, even output) from its first word's address up to, not with, its last's:
;;;;               the two core addresses of the control word at M (bits 41-24 and 17-0), or with 24-bit words of M and M+1
;;;;       8 (INT), 9 (OUT): N words between M and the selected equipment, at once
;;;;   cdc48-channel-active (cpu c): 1 while channel C moves words, one a processor step

(in-package :sys.cdc48)

;;; ---- constants ---------------------------------------------------------------------------------

(defconstant +no-word+ #xFFFFFFFFFFFFFFFF)      ; read-word: the input has ended

;;; ---- the state ---------------------------------------------------------------------------------

(defconstant +buffer+ 1024)

(declaim (type cdc48 *cpu*)
         (type u64 *insns* *slices* *loaded* *insn-limit* *slice-limit*)
         (type u8 *stop* *slice-done* *selected-equip* *tty-host-echo* *chan-int-mask*)
         (type u32 *tty-out-len* *pt-out-len*)
         (type (simple-array u8 (1024)) *tty-out* *pt-out-buf*)
         (type (simple-array u8 (7)) *chan-active* *chan-done* *chan-equip*)
         (type (simple-array u32 (7)) *chan-cur* *chan-lwa*))
(defvar *cpu* (make-cdc48))
(defparameter *insns* 0)
(defparameter *slices* 0)
(defparameter *loaded* 0)
(defparameter *insn-limit* 0)
(defparameter *slice-limit* 0)
(defparameter *stop* 0)
(defparameter *slice-done* 0)
(defparameter *selected-equip* 1)
(defparameter *tty-host-echo* 0)
(defparameter *chan-int-mask* 0)
(defparameter *tty-out* (make-array +buffer+ :element-type 'u8 :initial-element 0))
(defparameter *tty-out-len* 0)
(defparameter *pt-out-buf* (make-array +buffer+ :element-type 'u8 :initial-element 0))
(defparameter *pt-out-len* 0)
;; channels 1 to 6 (index 0 unused): the next word's address, and the one after the last
(defparameter *chan-active* (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *chan-done*   (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *chan-equip*  (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *chan-cur*    (make-array 7 :element-type 'u32 :initial-element 0))
(defparameter *chan-lwa*    (make-array 7 :element-type 'u32 :initial-element 0))

;; a reader: its bytes, the next one's place, their count, and (LOAD BUF LEN), at most +BUFFER+ bytes from guest memory
(defmacro define-reader (load bytes pos len)
  `(progn
     (declaim (type (simple-array u8 (1024)) ,bytes) (type u32 ,pos ,len))
     (defparameter ,bytes (make-array +buffer+ :element-type 'u8 :initial-element 0))
     (defparameter ,pos 0)
     (defparameter ,len 0)
     (defun ,load (buf len)
       (declare (type u32 buf len))
       (let ((n (min len +buffer+)))
         (declare (type u32 n))
         (dotimes (i n) (setf (aref ,bytes i) (mem-read 8 (+ buf i))))
         (setq ,pos 0 ,len n))
       nil)))

(define-reader pt-load-bytes *pt-in-buf* *pt-in-pos* *pt-in-len*)
(define-reader card-load-bytes *card-in-buf* *card-in-pos* *card-in-len*)

;;; ---- core --------------------------------------------------------------------------------------

(defun core-word (a)
  "the word at core address A"
  (declare (type u32 a))
  (let ((idx (logand a (- (cdc48-mwords) 1))))
    (declare (type u32 idx))
    (the u64
         (if (= (cdc48-word-bits) 24)
             (wrap 24 (mem-read 32 (* 4 idx) :be))
             (wrap 48 (mem-read 64 (* 8 idx) :be))))))

(defun core-set-word (a v)
  (declare (type u32 a) (type u64 v))
  (let ((idx (logand a (- (cdc48-mwords) 1))))
    (declare (type u32 idx))
    (if (= (cdc48-word-bits) 24)
        (mem-write 32 (* 4 idx) (wrap 24 v) :be)
        (mem-write 64 (* 8 idx) (wrap 48 v) :be)))
  nil)

(defun clear-core () (dotimes (i (cdc48-mwords)) (core-set-word i 0)) nil)

;;; ---- the console typewriter --------------------------------------------------------------------

;; the characters of the 6-bit BCD codes, 16 codes a line; ~% is the carriage return's, a code with no character a space
(declaim (type (simple-array u8 (64)) *bcd-characters*))
(defparameter *bcd-characters*
  (make-array 64 :element-type 'u8
                 :initial-contents (map 'list #'char-code (concatenate 'string
                                                                       (format nil "0123456789 =~%   ")
                                                                       "+ABCDEFGHI .)   "
                                                                       "-JKLMNOPQR!$*   "
                                                                       " /STUVWXYZ ,(   "))))

(defun bcd-to-ascii (c)
  (declare (type u8 c))
  (the u8 (aref *bcd-characters* (logand c 63))))

(defun tty-emit (ch)
  (declare (type u8 ch))
  (when (< *tty-out-len* +buffer+)
    (setf (aref *tty-out* *tty-out-len*) ch)
    (setq *tty-out-len* (+ *tty-out-len* 1)))
  (when (= *tty-host-echo* 1)
    (host-write-char ch))
  nil)

(defun tty-reset ()
  (setq *tty-out-len* 0 *pt-out-len* 0)
  nil)

(defun type-bcd (w)
  "a word's 6-bit characters, the one in its top bits first"
  (declare (type u64 w))
  (let ((chars (if (= (cdc48-word-bits) 24) 4 8)))
    (declare (type u32 chars))
    (dotimes (i chars)
      (let ((shift (* 6 (- (- chars 1) i))))
        (declare (type u32 shift))
        (tty-emit (bcd-to-ascii (logand (ash w (- shift)) 63))))))
  nil)

(defun punch (byte)
  (declare (type u8 byte))
  (when (< *pt-out-len* +buffer+)
    (setf (aref *pt-out-buf* *pt-out-len*) byte)
    (setq *pt-out-len* (+ *pt-out-len* 1)))
  nil)

;;; ---- the equipment -----------------------------------------------------------------------------
;; (N :SELECT CODE ...): equipment N, selected by EXF 0 CODE. :OUT FORM takes the word W; :IN (BYTES POS LEN) is a
;; reader, a byte a word, that has bytes left when EXF 7 :READY is sensed. A channel uses the selected equipment when that
;; goes its way, else the first row that does. :IF a fact of the machine's row that it takes.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *equipment*
    '((1 :select #o10 :out (type-bcd w))                 ; the typewriter, BCD characters
      (2 :select #o11 :out (tty-emit (logand w #x7F)))   ; the typewriter, one ASCII character a word
      (3 :select #o20 :in (*pt-in-buf* *pt-in-pos* *pt-in-len*) :ready #o220) ; the paper tape reader
      (4 :select #o30 :out (punch (logand w #xFF)))      ; the paper tape punch
      (5 :select #o34 :in (*card-in-buf* *card-in-pos* *card-in-len*) :ready #o234 :if :cards))) ; the card reader
  (defun equipment (&optional (key :select))
    "the rows of *EQUIPMENT* that have KEY"
    (remove-if-not (lambda (row) (getf (rest row) key)) *equipment*))
  (defun row-guard (row)
    (case (getf row :if)
      (:cards '(/= (cdc48-cards-p) 0))
      (otherwise nil)))
  (defun features-guard (features)
    (cond ((member :banked features) '(/= (cdc48-banked-p) 0))
          ((member :paged features) '(/= (cdc48-paged-p) 0))
          (t nil)))
  (defun code-clauses (code clauses)
    "COND's clauses: ((LO [HI]) [:WITH (FEATURE...)] FORM...), guarded at run time by the active model's features"
    (loop for ((lo hi) . body) in clauses
          for with = (when (eq (first body) :with) (second body))
          for match = (if hi `(and (>= ,code ,lo) (<= ,code ,hi)) `(= ,code ,lo))
          for guard = (and with (features-guard with))
          collect `(,(if guard `(and ,guard ,match) match) ,@(if with (cddr body) body)))))

(defmacro bytes-left-p (reader) `(< ,(second reader) ,(third reader)))

(defmacro select-equipment (code &rest clauses)
  `(cond ,@(loop for (n . row) in (equipment)
                 for g = (row-guard row)
                 for m = `(= ,code ,(getf row :select))
                 collect `(,(if g `(and ,g ,m) m) (setq *selected-equip* ,n)))
         ,@(code-clauses code clauses)))

(defmacro sense-equipment (code &rest clauses)
  `(cond ,@(loop for (nil . row) in (equipment :ready)
                 for g = (row-guard row)
                 for m = `(= ,code ,(getf row :ready))
                 collect `(,(if g `(and ,g ,m) m) (the u32 (if (bytes-left-p ,(getf row :in)) 1 0))))
         ,@(code-clauses code clauses)
         (t (the u32 0))))

(defmacro emit-by-equipment (equip)
  `(cond ,@(loop for (n . row) in (equipment :out)
                 for g = (row-guard row)
                 for m = `(= ,equip ,n)
                 collect `(,(if g `(and ,g ,m) m) ,(getf row :out)))))

(defmacro read-by-equipment (equip)
  `(cond ,@(loop for (n . row) in (equipment :in)
                 for (bytes pos nil) = (getf row :in)
                 for g = (row-guard row)
                 collect `((and ,@(when g (list g)) (= ,equip ,n) (bytes-left-p ,(getf row :in)))
                           (setq ,pos (+ ,pos 1))
                           (the u64 (aref ,bytes (- ,pos 1)))))
         (t +no-word+)))

(defmacro selected-or-first (way)
  (let ((rows (equipment way)))
    `(if (or ,@(loop for (n . row) in rows
                     for g = (row-guard row)
                     collect (if g `(and ,g (= *selected-equip* ,n)) `(= *selected-equip* ,n))))
         *selected-equip*
         ,(first (first rows)))))

(defun emit-word (equip w)
  "the word W to equipment EQUIP"
  (declare (type u8 equip) (type u64 w))
  (emit-by-equipment equip)
  nil)

(defun read-word (equip)
  "the next word of equipment EQUIP, or +NO-WORD+: it has ended, or gives none"
  (declare (type u8 equip))
  (read-by-equipment equip))

;;; ---- the channels ------------------------------------------------------------------------------

(defun io-reset ()
  (setq *selected-equip* 1 *chan-int-mask* 0)
  (tty-reset)
  (dotimes (c 7)
    (setf (aref *chan-active* c) 0
          (aref *chan-done* c) 0
          (aref *chan-equip* c) 1
          (aref *chan-cur* c) 0
          (aref *chan-lwa* c) 0))
  nil)

(defun channel-word (c)
  "channel C's next word moved -> 1, or 0 when it is at its end or its input is"
  (declare (type u32 c))
  (let ((cur (aref *chan-cur* c)) (e (aref *chan-equip* c)))
    (declare (type u32 cur) (type u8 e))
    (cond ((= cur (aref *chan-lwa* c)) (the u32 0))
          ((= (logand c 1) 0) (emit-word e (core-word cur)) (the u32 1))
          (t (let ((w (read-word e)))
               (declare (type u64 w))
               (if (= w +no-word+)
                   (the u32 0)
                   (progn (core-set-word cur w) (the u32 1))))))))

(defun tick-channels ()
  "a word of each active channel, and its end"
  (let ((mask (- (cdc48-mwords) 1)))
    (declare (type u32 mask))
    (loop for c from 1 to 6 do
      (when (= (aref *chan-active* c) 1)
        (let ((moved (channel-word c)))
          (declare (type u32 moved))
          (when (= moved 1)
            (setf (aref *chan-cur* c) (logand (+ (aref *chan-cur* c) 1) mask)))
          (when (or (= moved 0) (= (aref *chan-cur* c) (aref *chan-lwa* c)))
            (setf (aref *chan-active* c) 0
                  (aref *chan-done* c) 1))))))
  nil)

;;; ---- the processor's equipment hooks -----------------------------------------------------------

;; BODY with the core addresses A and B: a word of 48 bits, FIRST, has both, A from bit SHIFT up; a word of 24 has one,
;; so B is in SECOND
(defmacro with-two-addresses ((a b shift) (first second) &body body)
  `(let* ((mask (- (cdc48-mwords) 1))
          (w ,first)
          (,a (logand (if (= (cdc48-word-bits) 48) (ash w (- ,shift)) w) mask))
          (,b (logand (if (= (cdc48-word-bits) 48) w ,second) mask)))
     (declare (type u64 w) (type u32 mask ,a ,b))
     ,@body))

(defun cdc48-exf-select (cpu code)
  (declare (type cdc48 cpu) (type u32 code) (ignorable cpu))
  (select-equipment code
    ((#o40 #o47) (setq *chan-int-mask* (logand code 7)))
    ((#o50 #o57) :with (:banked :paged) (setf (cdc48-ob cpu) (logand code 7)))
    ((#o60 #o67) :with (:banked :paged) (setf (cdc48-ib cpu) (logand code 7)))
    ((#o100) :with (:banked :paged)
     (with-two-addresses (lo hi 18) ((aref (isa.cdc48::cdc48-r cpu) 0) (aref (isa.cdc48::cdc48-r cpu) 1))
       (setf (cdc48-bounds-lo cpu) lo (cdc48-bounds-hi cpu) hi (cdc48-protect cpu) 1)))
    ((#o101) :with (:banked :paged)
     (setf (cdc48-protect cpu) 0
           (cdc48-fault cpu) (logand (cdc48-fault cpu) (logxor #xFF +fault-bounds+))))
    ((#o120 #o137) :with (:paged)
     (setf (aref (cdc48-pif cpu) (- code #o120)) (logand (aref (isa.cdc48::cdc48-r cpu) 0) #x1FF)))
    ((#o140) :with (:paged) (setf (cdc48-reloc cpu) 1))
    ((#o141) :with (:paged) (setf (cdc48-reloc cpu) 0)))
  nil)

(defun cdc48-exf-sense (cpu code)
  (declare (type cdc48 cpu) (type u32 code) (ignorable cpu))
  (sense-equipment code
    ((#o150) :with (:banked :paged) (the u32 (if (/= (logand (cdc48-fault cpu) +fault-bounds+) 0) 1 0)))
    ((#o151) :with (:banked :paged) (the u32 (if (/= (logand (cdc48-fault cpu) +fault-bounds+) 0) 0 1)))
    ((#o201 #o206)
     (let ((done (aref *chan-done* (- code #o200))))
       (declare (type u8 done))
       (setf (aref *chan-done* (- code #o200)) 0)
       (the u32 done)))
    ((#o210) (the u32 1))))

;; the core address of the word M of a transfer or of a control word, through the operand bank or the page
(defmacro operand-address (m) `(cdc48-translate24 cpu (logand ,m #x7FFF) 0))

(defun start-channel (cpu c m)
  "buffer channel C by the control word at M"
  (declare (type cdc48 cpu) (type u32 c m))
  (with-two-addresses (fwa lwa 24) ((core-word (operand-address m)) (core-word (operand-address (+ m 1))))
    (setf (aref *chan-cur* c) fwa
          (aref *chan-lwa* c) lwa
          (aref *chan-equip* c) (if (= (logand c 1) 1) (selected-or-first :in) (selected-or-first :out))
          (aref *chan-done* c) (if (= fwa lwa) 1 0)
          (aref *chan-active* c) (if (= fwa lwa) 0 1)))
  nil)

(defmacro page-refuses-p (m write)
  `(and (/= (cdc48-paged-p) 0) (= (cdc48-pif-check cpu ,m ,write) 0)))

(defun move-word (cpu kind m)
  "a word between core at M and the selected equipment, KIND 8 in, 9 out -> 1, or 0: the page refuses it, or the input
   has ended"
  (declare (type cdc48 cpu) (type u32 kind m))
  (cond ((page-refuses-p m (if (= kind 8) 1 0)) (the u32 0))
        ((= kind 9) (emit-word *selected-equip* (core-word (operand-address m))) (the u32 1))
        (t (let ((w (read-word *selected-equip*)))
             (declare (type u64 w))
             (if (= w +no-word+)
                 (the u32 0)
                 (progn (core-set-word (operand-address m) w) (the u32 1)))))))

(defun cdc48-transfer (cpu kind m n)
  (declare (type cdc48 cpu) (type u32 kind m n))
  (cond ((and (>= kind 1) (<= kind 6))
         (start-channel cpu kind m)
         (the u32 1))
        ((or (= kind 8) (= kind 9))
         (dotimes (i n)
           (when (= (move-word cpu kind (logand (+ m i) #x7FFF)) 0)
             (return-from cdc48-transfer (the u32 0))))
         (the u32 1))
        (t (the u32 0))))

(defun isa.cdc48::cdc48-channel-active (cpu c)
  (declare (type cdc48 cpu) (type u32 c) (ignore cpu))
  (if (and (>= c 1) (<= c 6)) (the u32 (aref *chan-active* c)) (the u32 0)))
