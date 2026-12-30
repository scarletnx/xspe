;;;; str.lisp - long and string operands: extended moves and compares, searches, translation, Unicode, checksum, trees.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 7, each instruction under its name; [QEMU] target/s390x/tcg/mem_helper.c (LGPL-2.1-or-later) as
;;;; the second source. The operands lie in registers: an address in R, and for most a length in R+1, which count
;;;; 24, 31 or 64 bits of address and 32 or 64 of length, as the addressing mode has it.
;;;;
;;;; An instruction that may end with condition code 3 "when a CPU-determined number of bytes has been processed"
;;;; does so here after +UNIT+ bytes: at least the 256 that every one of them promises. The registers then stand
;;;; where the next execution goes on.

(in-package :isa.s390)

(defconstant +unit+ 4096)

(defmacro la-of (r) "the address that register R holds" `(s390-mask-addr cpu (g64 ,r)))
(defmacro len-of (r) "the operand length in register R: 32 bits, or 64 in the 64-bit addressing mode"
  `(if (= (s390-amode cpu) 64) (g64 ,r) (g32 ,r)))
(defmacro set-len (r v)
  `(if (= (s390-amode cpu) 64) (set-g64 ,r ,v) (set-g32 ,r (wrap 32 ,v))))
(defmacro odd (r) `(logior ,r 1))
(defmacro even-pairs () '(progn (check-even-reg r1) (check-even-reg r2)))
(defmacro step+ (a n) "A, N bytes on" `(setq ,a (ea+ ,a ,n)))
(defmacro a64 (&rest bindings)
  "a LET* whose variables are 64-bit" 
  (let ((b (car bindings)) (body (cdr bindings)))
    `(let* ,b (declare (type (unsigned-byte 64) ,@(mapcar #'car b))) ,@body)))

;;; ---- Checksum ---------------------------------------------------------------

;; words added with the carry out of bit 32 put back; the last one filled with zeros on the right
(defs390 cksm (:since :esa390) (:doc "Checksum")
  (check-even-reg r2)
  (a64 ((a (la-of r2)) (n (len-of (odd r2))) (todo (min n +unit+)) (left todo) (sum (g32 r1)))
    (loop while (> left 0) do
      (let ((w 0))
        (declare (type (unsigned-byte 32) w))
        (dotimes (k 4)
          (setq w (wrap 32 (logior (ash w 8) (if (> left 0) (with-ar r2 (mem 8 a)) 0))))
          (when (> left 0) (step+ a 1) (decf left)))
        (setq sum (+ sum w))
        (when (> sum #xFFFFFFFF) (setq sum (+ (wrap 32 sum) 1)))))
    (set-g32 r1 (wrap 32 sum))
    (set-la r2 a)
    (set-len (odd r2) (- n todo))
    (set-cc (if (= n todo) 0 3))))

;;; ---- Moves and compares of 32- and 64-bit lengths ---------------------------

(defmacro def-long-extended (move compare size pad)
  "MOVE and COMPARE of SIZE-byte characters, the short operand filled with PAD"
  `(progn
     (defs390 ,move (:since :esa390) (:doc ,(if (= size 1) "Move Long Extended" "Move Long Unicode"))
       (even-pairs)
       (a64 ((a1 (la-of r1)) (l1 (len-of (odd r1))) (a2 (la-of r2)) (l2 (len-of (odd r2)))
             (pad ,pad) (cc (cond ((= l1 l2) 0) ((< l1 l2) 1) (t 2))) (n 0))
         ,@(when (= size 2) '((when (/= (logand (logior l1 l2) 1) 0) (raise :specification))))
         (loop while (and (> l1 0) (< n +unit+)) do
           (let ((c (if (> l2 0) (with-ar r2 (mem ,(* 8 size) a2)) pad)))
             (when (> l2 0) (step+ a2 ,size) (decf l2 ,size))
             (with-ar r1 (set-mem ,(* 8 size) a1 c))
             (step+ a1 ,size) (decf l1 ,size) (incf n ,size)))
         (set-la r1 a1) (set-len (odd r1) l1)
         (set-la r2 a2) (set-len (odd r2) l2)
         (set-cc (if (> l1 0) 3 cc))))
     (defs390 ,compare (:since ,(if (= size 1) :esa390 :zarch))
       (:doc ,(if (= size 1) "Compare Logical Long Extended" "Compare Logical Long Unicode"))
       (even-pairs)
       (a64 ((a1 (la-of r1)) (l1 (len-of (odd r1))) (a2 (la-of r2)) (l2 (len-of (odd r2)))
             (pad ,pad) (cc 0) (n 0))
         ,@(when (= size 2) '((when (/= (logand (logior l1 l2) 1) 0) (raise :specification))))
         (loop while (and (= cc 0) (< n +unit+) (or (> l1 0) (> l2 0))) do
           (let ((c1 (if (> l1 0) (with-ar r1 (mem ,(* 8 size) a1)) pad))
                 (c2 (if (> l2 0) (with-ar r2 (mem ,(* 8 size) a2)) pad)))
             (cond ((< c1 c2) (setq cc 1))
                   ((> c1 c2) (setq cc 2))
                   (t (when (> l1 0) (step+ a1 ,size) (decf l1 ,size))
                      (when (> l2 0) (step+ a2 ,size) (decf l2 ,size))
                      (incf n ,size)))))
         (set-la r1 a1) (set-len (odd r1) l1)
         (set-la r2 a2) (set-len (odd r2) l2)
         (set-cc (if (and (= cc 0) (or (> l1 0) (> l2 0))) 3 cc))))))

;; the padding character is in the rightmost bits of the second-operand address, which addresses nothing
(def-long-extended mvcle clcle 1 (wrap 8 (+ (reg-or-0 b1) d1)))
(def-long-extended mvclu clclu 2 (wrap 16 (+ (reg-or-0 b1) (disp20 dl dh))))

;;; ---- Strings that a character ends ------------------------------------------

(defmacro end-char (bits)
  "the ending character, the rightmost BITS of R0; the bits left of it in the low word must be zeros"
  `(progn (when (/= (bit-field (g64 0) ,bits ,(- 32 bits)) 0) (raise :specification))
          (wrap ,bits (g64 0))))

(defs390 clst (:since :esa390) (:doc "Compare Logical String")
  (a64 ((e (end-char 8)) (a1 (la-of r1)) (a2 (la-of r2)) (n 0) (cc 3))
    (loop while (and (= cc 3) (< n +unit+)) do
      (let ((c1 (with-ar r1 (mem 8 a1))) (c2 (with-ar r2 (mem 8 a2))))
        (cond ((and (= c1 e) (= c2 e)) (setq cc 0))
              ;; the string that ends first is the low one, whatever the characters
              ((= c1 e) (setq cc 1))
              ((= c2 e) (setq cc 2))
              ((< c1 c2) (setq cc 1))
              ((> c1 c2) (setq cc 2))
              (t (step+ a1 1) (step+ a2 1) (incf n)))))
    (when (/= cc 0) (set-la r1 a1) (set-la r2 a2))
    (set-cc cc)))

(defs390 mvst (:since :esa390) (:doc "Move String")
  (a64 ((e (end-char 8)) (a1 (la-of r1)) (a2 (la-of r2)) (n 0) (cc 3))
    (loop while (and (= cc 3) (< n +unit+)) do
      (let ((c (with-ar r2 (mem 8 a2))))
        (with-ar r1 (set-mem 8 a1 c))
        (if (= c e)
            (setq cc 1)
            (progn (step+ a1 1) (step+ a2 1) (incf n)))))
    (set-la r1 a1)
    (when (= cc 3) (set-la r2 a2))
    (set-cc cc)))

(defmacro def-search (name since doc size)
  "search from the address in R2 for the character in R0, up to the address in R1"
  `(defs390 ,name (:since ,since) (:doc ,doc)
     (a64 ((e (end-char ,(* 8 size))) (a (la-of r2))
           (end ,(if (= size 1) '(la-of r1) '(ea+ (la-of r1) (logand (logxor (g64 r1) (g64 r2)) 1))))
           (n 0) (cc 3))
       (loop while (and (= cc 3) (< n +unit+)) do
         (cond ((= a end) (setq cc 2))
               ((= (with-ar r2 (mem ,(* 8 size) a)) e) (setq cc 1))
               (t (step+ a ,size) (incf n ,size))))
       (when (= cc 1) (set-la r1 a))
       (when (= cc 3) (set-la r2 a))
       (set-cc cc))))
(def-search srst  :esa390 "Search String" 1)
(def-search srstu :zarch  "Search String Unicode" 2)

;; Two operands with signed lengths (a negative one counts as zero and stays), the shorter filled with the byte of
;; R1. The registers end at the first bytes of the last equal run: BASE of that run, CUR of the bytes compared
(defs390 cuse (:since :esa390) (:doc "Compare Until Substring Equal")
  (even-pairs)
  (a64 ((want (wrap 8 (g64 0))) (pad (wrap 8 (g64 1)))
        (a1 (la-of r1)) (a2 (la-of r2)) (l1 (len-of (odd r1))) (l2 (len-of (odd r2)))
        (top (if (= (s390-amode cpu) 64) 63 31))
        (neg1 (bit-at l1 top)) (neg2 (bit-at l2 top))
        (run 0) (n 0) (cc 4) (c1 0) (c2 0) (m1 0) (m2 0))
    (when (= neg1 1) (setq l1 0))
    (when (= neg2 1) (setq l2 0))
    (setq c1 a1 c2 a2 m1 l1 m2 l2)
    (when (= want 0) (setq cc 0))
    (loop while (= cc 4) do
      (if (and (= m1 0) (= m2 0))
          (setq cc (if (> run 0) 1 2))
          (let ((b1 (if (> m1 0) (with-ar r1 (mem 8 c1)) pad))
                (b2 (if (> m2 0) (with-ar r2 (mem 8 c2)) pad)))
            (when (> m1 0) (step+ c1 1) (decf m1))
            (when (> m2 0) (step+ c2 1) (decf m2))
            (incf n)
            (if (= b1 b2)
                (progn (incf run) (when (= run want) (setq cc 0)))
                (progn (setq a1 c1 a2 c2 l1 m1 l2 m2 run 0)
                       (when (and (>= n +unit+) (or (> m1 0) (> m2 0))) (setq cc 3)))))))
    (set-la r1 a1) (set-la r2 a2)
    (when (= neg1 0) (set-len (odd r1) l1))
    (when (= neg2 0) (set-len (odd r2) l2))
    (set-cc cc)))

;;; ---- Translation ------------------------------------------------------------

(defs390 tre (:since :esa390) (:doc "Translate Extended")
  (check-even-reg r1)
  (a64 ((a (la-of r1)) (l (len-of (odd r1))) (table (la-of r2)) (test (wrap 8 (g64 0))) (n 0) (cc 3))
    (loop while (and (= cc 3) (< n +unit+)) do
      (if (= l 0)
          (setq cc 0)
          (let ((c (with-ar r1 (mem 8 a))))
            (if (= c test)
                (setq cc 1)
                (let ((v (with-ar r2 (mem 8 (ea+ table c)))))
                  (with-ar r1 (set-mem 8 a v))
                  (step+ a 1) (decf l) (incf n))))))
    (when (and (= cc 3) (= l 0)) (setq cc 0))
    (set-la r1 a) (set-len (odd r1) l)
    (set-cc cc)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tro-form (name doc from to etf2)
    "TRANSLATE of FROM-byte characters to TO-byte ones. ETF2: with the ETF2-enhancement facility (z9), which gives
     the M3 field its C bit, no test character, and every table a doubleword boundary; a 64K table's was a 4K one"
    (let ((mask (if (or etf2 (= from 1)) #xFFFFFFFFFFFFFFF8 #xFFFFFFFFFFFFF000)))
      `(defs390 ,name ,@(if etf2 '((:since :zarch)) '((:since :esa390) (:until :esa390))) (:doc ,doc)
         (check-even-reg r1)
         (a64 ((a1 (la-of r1)) (l (len-of (odd r1))) (a2 (la-of r2)) (table (logand (la-of 1) ,mask))
               (test (wrap ,(* 8 to) (g64 0))) (n 0) (cc 3))
           ,@(when (= from 2) '((when (= (logand l 1) 1) (raise :specification))))
           (loop while (and (= cc 3) (< n +unit+)) do
             (if (= l 0)
                 (setq cc 0)
                 (let* ((idx (with-ar r2 (mem ,(* 8 from) a2)))
                        (f (with-ar 1 (mem ,(* 8 to) (ea+ table (* ,to idx))))))
                   (if (and (= f test) ,@(when etf2 '((= (logand m3 1) 0))))
                       (setq cc 1)
                       (progn (with-ar r1 (set-mem ,(* 8 to) a1 f))
                              (step+ a1 ,to) (step+ a2 ,from) (decf l ,from) (incf n ,from))))))
           (when (and (= cc 3) (= l 0)) (setq cc 0))
           (set-la r1 a1) (set-len (odd r1) l) (set-la r2 a2)
           (set-cc cc))))))

(defmacro def-tro (name doc from to)
  `(progn ,(tro-form name doc from to nil) ,(tro-form name doc from to t)))
(def-tro troo "Translate One to One" 1 1)
(def-tro trot "Translate One to Two" 1 2)
(def-tro trto "Translate Two to One" 2 1)
(def-tro trtt "Translate Two to Two" 2 2)

;; TRANSLATE AND TEST puts the argument's address in R1 (of 24 bits only those, of 31 also a zero left of them) and
;; the function byte in the low byte of R2
(defmacro set-trt-address (a)
  `(if (= (s390-amode cpu) 24)
       (set-g32 1 (logior (logand (g32 1) #xFF000000) ,a))
       (set-la 1 ,a)))

(defs390 trtr (:since :zarch) (:doc "Translate and Test Reverse")
  (a64 ((a (ea-bd b1 d1)) (table (ea-bd b2 d2)) (cc 0))
    (dotimes (k (+ l 1))
      (when (= cc 0)
        (let* ((p (ea+ a (- k))) (idx (mem 8 p)) (f (with-ar b2 (mem 8 (ea+ table idx)))))
          (when (/= f 0)
            (set-trt-address p)
            (set-g32 2 (logior (logand (g32 2) #xFFFFFF00) f))
            (setq cc (if (= k l) 2 1))))))
    (set-cc cc)))

(defmacro def-trte (name doc dir)
  "TRANSLATE AND TEST (REVERSE) EXTENDED: M3's A bit makes the arguments two bytes, F the function codes, and L gives
   those arguments above 255 the code zero. The function code found fills R2, or its low word"
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (check-even-reg r1)
     (a64 ((as (if (= (bit-at m3 3) 1) 2 1)) (fs (if (= (bit-at m3 2) 1) 2 1)) (limit (bit-at m3 1))
           (a (la-of r1)) (l (len-of (odd r1))) (table (logand (la-of 1) #xFFFFFFFFFFFFFFF8))
           (n 0) (f 0) (cc 3))
       (when (and (= as 2) (= (logand l 1) 1)) (raise :specification))
       (loop while (and (= cc 3) (< n +unit+)) do
         (if (= l 0)
             (setq cc 0)
             (let* ((arg (with-ar r1 (if (= as 2) (mem 16 a) (mem 8 a))))
                    (p (ea+ table (* fs arg))))
               (setq f (cond ((and (= limit 1) (> arg 255)) 0)
                             ((= fs 2) (with-ar 1 (mem 16 p)))
                             (t (with-ar 1 (mem 8 p)))))
               (if (/= f 0)
                   (setq cc 1)
                   (progn (step+ a (* ,dir as)) (decf l as) (incf n as))))))
       (when (and (= cc 3) (= l 0)) (setq cc 0))
       ;; R2 first: when it is one of the pair, the address or the length is what stays in it
       (when (/= cc 3) (set-len r2 f))
       (set-la r1 a) (set-len (odd r1) l)
       (set-cc cc))))
(def-trte trte  "Translate and Test Extended" 1)
(def-trte trtre "Translate and Test Reverse Extended" -1)

;;; ---- Unicode ----------------------------------------------------------------
;;;
;;; Each of the six conversions reads one character of the second operand into C, its bytes in N, with ST
;;; 0 (read), 1 (the operand ends before the character does) or 2 (not a character); W is M3's well-formedness
;;; bit, of the ETF3-enhancement facility: z/Architecture's alone here.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun utf-read-form (from)
    (ecase from
      (8 `(let ((s0 (mem 8 a2)) (s1 0) (s2 0) (s3 0))
            (cond ((< s0 #x80) (setq c s0 n 1))
                  ((or (< s0 #xC0) (> s0 #xF7) (and w (or (< s0 #xC2) (> s0 #xF4)))) (setq st 2))
                  (t (setq n (cond ((< s0 #xE0) 2) ((< s0 #xF0) 3) (t 4)))
                     (if (< l2 n)
                         (setq st 1)
                         (progn
                           (setq s1 (mem 8 (ea+ a2 1)))
                           (when (> n 2) (setq s2 (mem 8 (ea+ a2 2))))
                           (when (> n 3) (setq s3 (mem 8 (ea+ a2 3))))
                           (setq c (cond ((= n 2) (logior (ash (logand s0 #x1F) 6) (logand s1 #x3F)))
                                         ((= n 3) (logior (ash (logand s0 #x0F) 12) (ash (logand s1 #x3F) 6)
                                                          (logand s2 #x3F)))
                                         (t (logior (ash (logand s0 7) 18) (ash (logand s1 #x3F) 12)
                                                    (ash (logand s2 #x3F) 6) (logand s3 #x3F)))))
                           (when (and w (or (/= (logand s1 #xC0) #x80)
                                            (and (> n 2) (/= (logand s2 #xC0) #x80))
                                            (and (> n 3) (/= (logand s3 #xC0) #x80))
                                            ;; the ranges of the second byte: no longer form than needed, no
                                            ;; surrogate, nothing above 10FFFF
                                            (and (= n 3) (or (< c #x800) (= (bit-field c 11 5) #x1B)))
                                            (and (= n 4) (or (< c #x10000) (> c #x10FFFF)))))
                             (setq st 2))))))))
      (16 `(if (< l2 2)
               (setq st 1)
               (let ((h (mem 16 a2)))
                 (cond ((/= (bit-field h 10 6) #x36)
                        (setq c h n 2)
                        ;; a low surrogate alone: "not available on the IBM z13 and earlier models"
                        (when (and w (= (bit-field h 10 6) #x37)) (setq st 2)))
                       ((< l2 4) (setq st 1))
                       (t (let ((lo (mem 16 (ea+ a2 2))))
                            (setq n 4 c (+ #x10000 (logior (ash (logand h #x3FF) 10) (logand lo #x3FF))))
                            (when (and w (/= (bit-field lo 10 6) #x37)) (setq st 2))))))))
      (32 `(if (< l2 4)
               (setq st 1)
               (progn (setq c (mem 32 a2) n 4)
                      (when (or (and (>= c #xD800) (<= c #xDBFF)) (> c #x10FFFF)) (setq st 2)))))))
  (defun utf-size-form (to)
    (ecase to
      (8 '(cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4)))
      (16 '(if (< c #x10000) 2 4))
      (32 4)))
  (defun utf-write-form (to)
    (ecase to
      (8 `(cond ((= m 1) (set-mem 8 a1 c))
                (t (set-mem 8 a1 (cond ((= m 2) (logior #xC0 (bit-field c 6 5)))
                                       ((= m 3) (logior #xE0 (bit-field c 12 4)))
                                       (t (logior #xF0 (bit-field c 18 3)))))
                   (when (= m 4) (set-mem 8 (ea+ a1 1) (logior #x80 (bit-field c 12 6))))
                   (when (>= m 3) (set-mem 8 (ea+ a1 (- m 2)) (logior #x80 (bit-field c 6 6))))
                   (set-mem 8 (ea+ a1 (- m 1)) (logior #x80 (bit-field c 0 6))))))
      (16 `(if (= m 2)
               (set-mem 16 a1 (wrap 16 c))
               (progn (set-mem 16 a1 (logior #xD800 (wrap 10 (ash (- c #x10000) -10))))
                      (set-mem 16 (ea+ a1 2) (logior #xDC00 (bit-field c 0 10))))))
      (32 `(set-mem 32 a1 c))))
  (defun utf-form (name doc from to range w)
    `(defs390 ,name ,@range (:doc ,doc)
       (even-pairs)
       (a64 ((a1 (la-of r1)) (l1 (len-of (odd r1))) (a2 (la-of r2)) (l2 (len-of (odd r2))) (total 0) (cc 3))
         (let ((w ,w))
           (loop while (and (= cc 3) (< total +unit+)) do
             (let ((c 0) (n 0) (st 0) (m 0))
               (declare (type (unsigned-byte 32) c) (type (unsigned-byte 8) n st m))
               ,(if (= from 8) `(if (= l2 0) (setq st 1) (with-ar r2 ,(utf-read-form 8))) `(with-ar r2 ,(utf-read-form from)))
               (cond ((= st 1) (setq cc 0))
                     ((= st 2) (setq cc 2))
                     (t (setq m ,(utf-size-form to))
                        (if (< l1 m)
                            (setq cc 1)
                            (progn (with-ar r1 ,(utf-write-form to))
                                   (step+ a1 m) (decf l1 m) (step+ a2 n) (decf l2 n) (incf total n))))))))
         (set-la r1 a1) (set-len (odd r1) l1)
         (set-la r2 a2) (set-len (odd r2) l2)
         (set-cc cc)))))

(defmacro def-utf (name doc from to &key esa)
  `(progn ,@(when esa (list (utf-form name doc from to '((:since :esa390) (:until :esa390)) nil)))
          ,(utf-form name doc from to '((:since :zarch)) (if (= from 32) nil '(= (logand m3 1) 1)))))
(def-utf cu12 "Convert UTF-8 to UTF-16" 8 16 :esa t)
(def-utf cu14 "Convert UTF-8 to UTF-32" 8 32)
(def-utf cu21 "Convert UTF-16 to UTF-8" 16 8 :esa t)
(def-utf cu24 "Convert UTF-16 to UTF-32" 16 32)
(def-utf cu41 "Convert UTF-32 to UTF-8" 32 8)
(def-utf cu42 "Convert UTF-32 to UTF-16" 32 16)

;;; ---- Sorting ----------------------------------------------------------------

;; COMPARE AND FORM CODEWORD: units of a halfword, or of six bytes in the 64-bit addressing mode ([ZPOP] figures
;; 7-207 to 7-210). R1 and R3 address the operands, R2 is the index and becomes the codeword.
(defs390 cfc (:since :s370xa) (:doc "Compare and Form Codeword")
  (a64 ((ea (wrap 64 (+ (reg-or-0 b1) d1))) (limit (logand ea #x7FFE)) (ctl (logand ea 1))
        (wide (if (= (s390-amode cpu) 64) 1 0)) (size (if (= wide 1) 6 2))
        (index (wrap 16 (g64 2))) (cc 4))
    (when (/= (logand (logior (g64 1) (g64 2) (g64 3)) 1) 0) (raise :specification))
    (loop while (= cc 4) do
      (if (> index limit)
          (progn (set-len 2 (logior (len-of 3) (if (= wide 1) #x8000000000000000 #x80000000)))
                 (setq cc 0))
          (a64 ((p1 (ea+ (la-of 1) index)) (p3 (ea+ (la-of 3) index))
                (u1 (with-ar 1 (mem 16 p1))) (u3 (with-ar 3 (mem 16 p3))))
            (when (= wide 1)
              (setq u1 (logior (ash u1 32) (with-ar 1 (mem 32 (ea+ p1 2))))
                    u3 (logior (ash u3 32) (with-ar 3 (mem 32 (ea+ p3 2))))))
            (incf index size)
            (when (/= u1 u3)
              (let* ((swap (if (= ctl 0) (> u1 u3) (< u1 u3)))
                     (ones (if (= wide 1) #xFFFFFFFFFFFF #xFFFF))
                     (word (if (= ctl 0) (logxor (max u1 u3) ones) (min u1 u3))))
                (set-len 2 (wrap 64 (logior (ash index (if (= wide 1) 48 16)) word)))
                (when swap
                  (a64 ((x (len-of 1)) (y (len-of 3))) (set-len 1 y) (set-len 3 x)))
                (setq cc (if swap 2 1)))))))
    (set-cc cc)))

;; UPDATE TREE: from the node in R5 to the root, whose parent has the index zero; R0 and R1 keep the higher codeword
(defs390 upt (:since :s370xa) (:doc "Update Tree")
  (a64 ((wide (if (= (s390-amode cpu) 64) 1 0)) (node (if (= wide 1) 16 8)) (cc 4))
    (when (/= (logand (logior (g64 4) (g64 5)) (- node 1)) 0) (raise :specification))
    (loop while (= cc 4) do
      (a64 ((next (logand (ash (len-of 5) -1) (wrap 64 (- node)))))
        (cond ((= next 0) (set-len 5 0) (setq cc 1))
              ((= (bit-at (g64 0) (if (= wide 1) 63 31)) 1) (set-len 5 next) (setq cc 3))
              (t (a64 ((p (s390-mask-addr cpu (wrap 64 (+ (len-of 4) next))))
                       (q (ea+ p (ash node -1)))
                       (code (with-ar 4 (if (= wide 1) (mem 64 p) (mem 32 p))))
                       (rest (with-ar 4 (if (= wide 1) (mem 64 q) (mem 32 q))))
                       (mine (len-of 0)))
                   (cond ((= mine code) (set-len 2 code) (set-len 3 rest) (setq cc 0))
                         ((< mine code)
                          (with-ar 4
                            (if (= wide 1)
                                (progn (set-mem 64 p mine) (set-mem 64 q (g64 1)))
                                (progn (set-mem 32 p (wrap 32 mine)) (set-mem 32 q (g32 1)))))
                          (set-len 0 code) (set-len 1 rest)))
                   (set-len 5 next))))))
    (set-cc cc)))
