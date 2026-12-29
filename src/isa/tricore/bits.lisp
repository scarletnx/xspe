;;;; bits.lisp - Infineon TriCore bit counts, fields, single-bit logic, packing, CRC, and stepped division.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 2, chapter 3. The manual leaves a field with POS +
;;;; WIDTH > 32 or WIDTH 0 undefined; the formulas here are its pseudo-code
;;;; without that condition.

(in-package :isa.tricore)

;;; ---- Counts and rearrangements ---------------------------------------------

(deftricore rr.clz      (:doc "CLZ D[c], D[a]") (set-d d (clz 32 (gd s1))))
(deftricore rr.clo      (:doc "CLO D[c], D[a]") (set-d d (clz 32 (tc-not (gd s1)))))
(deftricore rr.cls      (:doc "CLS D[c], D[a]")
  (let ((x (gds s1))) (set-d d (- (clz 32 (wrap 32 (if (< x 0) (- -1 x) x))) 1))))
(deftricore rr.popcnt-w (:since :tc162) (:doc "POPCNT.W D[c], D[a]") (set-d d (popcnt 32 (gd s1))))
(deftricore rr.parity   (:doc "PARITY D[c], D[a]: the parity of each byte")
  (let ((a (gd s1))) (set-d d (tc-lanes 8 :u ((x a)) (logand (popcnt 8 x) 1)))))

(deftricore rr.bmerge (:doc "BMERGE D[c], D[a], D[b]: D[a][15:0] on the odd bits, D[b][15:0] on the even")
  (let ((a (gd s1)) (b (gd s2)) (r 0))
    (declare (type (unsigned-byte 32) a b r))
    (dotimes (i 16)
      (setq r (logior r (ash (bit-at a i) (+ i i 1)) (ash (bit-at b i) (+ i i)))))
    (set-d d r)))
(deftricore rr.bsplit (:doc "BSPLIT E[c], D[a]: the even bits in the low word, the odd ones in the high")
  (let ((a (gd s1)) (even 0) (odd 0))
    (declare (type (unsigned-byte 32) a even odd))
    (dotimes (i 16)
      (setq even (logior even (ash (bit-at a (+ i i)) i))
            odd (logior odd (ash (bit-at a (+ i i 1)) i))))
    (set-e d (logior (ash odd 32) even))))

(deftricore rc.shuffle (:since :tc162) (:doc "SHUFFLE D[c], D[a], const9")
  ;; result byte I is the byte of D[a] that const9[2I+1:2I] names; const9[8] reverses the bits of each
  (let ((a (gd s1)) (r 0))
    (declare (type (unsigned-byte 32) a r))
    (dotimes (i 4)
      (let ((x (bit-field a (* 8 (bit-field const9 (+ i i) 2)) 8)))
        (declare (type (unsigned-byte 8) x))
        (setq r (logior r (ash (if (= (bit-at const9 8) 1) (bitrev 8 x) x) (* 8 i))))))
    (set-d d r)))

;;; ---- Fields ----------------------------------------------------------------

(defun tc-extr (x pos w sign)
  "The W bits of X from POS, zero- or (SIGN 1) sign-extended -> 32 bits."
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) pos w) (type (unsigned-byte 1) sign))
  (let ((v (logand (ash x (- pos)) (- (ash 1 w) 1))))
    (declare (type (unsigned-byte 32) v))
    (if (and (= sign 1) (> w 0) (= (bit-at v (- w 1)) 1))
        (wrap 32 (- v (ash 1 w)))
        v)))

(defun tc-insert (x y pos w)
  "X with the W bits from POS replaced by the low bits of Y."
  (declare (type (unsigned-byte 32) x y) (type (unsigned-byte 8) pos w))
  (let ((m (wrap 32 (ash (- (ash 1 w) 1) pos))))
    (declare (type (unsigned-byte 32) m))
    (logior (logandc2 x m) (logand (wrap 32 (ash y pos)) m))))

(defun tc-imask (y pos w)
  "IMASK: the mask of the field in the high word, Y at the field in the low one."
  (declare (type (unsigned-byte 32) y) (type (unsigned-byte 8) pos w))
  (logior (ash (wrap 32 (ash (- (ash 1 w) 1) pos)) 32) (wrap 32 (ash y pos))))

(defmacro def-tc-fields (&rest specs)
  "Each (FMT.OP FORM): FORM with P the position and W the width, from the format's fields: both fields
   (PW), the position in D[d] (RW), or E[d], the position in its low word and the width in its high one (RR)."
  `(progn
     ,@(loop
         for (name form) in specs
         for s = (symbol-name name)
         for fmt = (subseq s 0 (position #\. s))
         collect `(deftricore ,name (:doc ,(format nil "~A" name))
                    ,(cond ((string= (subseq fmt 2) "PW") `(let ((p pos) (w width)) ,form))
                           ((string= (subseq fmt 2) "RW") `(let ((p (logand (gd s3) 31)) (w width)) ,form))
                           (t `(progn
                                 (tc-pair s3)
                                 (let ((p (logand (gd s3) 31)) (w (logand (reg d (logior s3 1)) 31)))
                                   ,form))))))))

(def-tc-fields
  (rrpw.extr   (set-d d (tc-extr (gd s1) p w 1)))
  (rrrw.extr   (set-d d (tc-extr (gd s1) p w 1)))
  (rrrr.extr   (set-d d (tc-extr (gd s1) p w 1)))
  (rrpw.extr-u (set-d d (tc-extr (gd s1) p w 0)))
  (rrrw.extr-u (set-d d (tc-extr (gd s1) p w 0)))
  (rrrr.extr-u (set-d d (tc-extr (gd s1) p w 0)))
  (rcpw.insert (set-d d (tc-insert (gd s1) const4 p w)))
  (rcrw.insert (set-d d (tc-insert (gd s1) const4 p w)))
  (rcrr.insert (set-d d (tc-insert (gd s1) const4 p w)))
  (rrpw.insert (set-d d (tc-insert (gd s1) (gd s2) p w)))
  (rrrw.insert (set-d d (tc-insert (gd s1) (gd s2) p w)))
  (rrrr.insert (set-d d (tc-insert (gd s1) (gd s2) p w)))
  (rcpw.imask  (set-e d (tc-imask const4 p w)))
  (rcrw.imask  (set-e d (tc-imask const4 p w)))
  (rrpw.imask  (set-e d (tc-imask (gd s2) p w)))
  (rrrw.imask  (set-e d (tc-imask (gd s2) p w))))

(deftricore rrpw.dextr (:doc "DEXTR D[c], D[a], D[b], pos")
  (set-d d (ash (logior (ash (gd s1) 32) (gd s2)) (- pos 32))))
(deftricore rrrr.dextr (:doc "DEXTR D[c], D[a], D[b], D[d]")
  (set-d d (ash (logior (ash (gd s1) 32) (gd s2)) (- (logand (gd s3) 31) 32))))

;;; ---- Single-bit logic ------------------------------------------------------

(defmacro def-tc-bit-logic ()
  "The .T instructions on X = D[a][pos1] and Y = D[b][pos2]: OP.T alone, SH.OP.T shifted into D[c], and
   AND.OP.T and OR.OP.T combined with D[c][0], for the four OPs that have them."
  (let ((ops '((and (logand x y)) (andn (logand x (logxor y 1))) (nor (logxor (logior x y) 1)) (or (logior x y))
               (nand (logxor (logand x y) 1)) (orn (logior x (logxor y 1)))
               (xnor (logxor x y 1)) (xor (logxor x y)))))
    `(progn
       ,@(loop
           for (op form) in ops
           append
           (flet ((insn (name result)
                    `(deftricore ,name (:doc ,(format nil "~A D[c], D[a], pos1, D[b], pos2" name))
                       (let* ((x (bit-at (gd s1) pos1)) (y (bit-at (gd s2) pos2)) (z ,form))
                         (declare (type (unsigned-byte 1) x y z))
                         (set-d d ,result)))))
             `(,(insn (tc-name :bit op '-t) 'z)
               ,(insn (tc-name :bit 'sh- op '-t) '(logior (wrap 32 (ash (gd d) 1)) z))
               ,@(when (member op '(and andn nor or))
                   (list (insn (tc-name :bit 'and- op '-t) '(logand (gd d) (logior #xFFFFFFFE z)))
                         (insn (tc-name :bit 'or- op '-t) '(logior (gd d) z))))))))))
(def-tc-bit-logic)

(deftricore bit.ins-t (:doc "INS.T D[c], D[a], pos1, D[b], pos2")
  (set-d d (tc-insert (gd s1) (bit-at (gd s2) pos2) pos1 1)))
(deftricore bit.insn-t (:doc "INSN.T D[c], D[a], pos1, D[b], pos2")
  (set-d d (tc-insert (gd s1) (logxor (bit-at (gd s2) pos2) 1) pos1 1)))

;;; ---- The index of the largest or smallest halfword -------------------------

(defmacro def-tc-ix (&rest specs)
  "Each (OP SIGN BETTER): E[c] is E[d], (best value, its index, the running index), after D[b]'s two halves."
  `(progn
     ,@(loop
         for (op sign better) in specs
         collect
         `(deftricore ,(tc-name :rrr op) (:doc ,(format nil "~A E[c], E[d], D[b]" op))
            (let* ((e (ge s3)) (b (gd s2)) (ix (wrap 16 e))
                   ,@(loop for (var form) in '((lo (bit-field b 0 16)) (hi (bit-field b 16 16))
                                               (best (bit-field e 32 16)))
                           collect `(,var ,(if (eq sign :s) `(sext 16 ,form) form)))
                   (next (wrap 16 (+ ix 2))))
              (declare (type (unsigned-byte 64) e) (type (unsigned-byte 32) b) (type (unsigned-byte 16) ix next))
              (set-e d
                     (cond ((and (not (,better hi lo)) (,better lo best))
                            (logior (ash (wrap 16 lo) 32) (ash ix 16) next))
                           ((and (,better hi lo) (,better hi best))
                            (logior (ash (wrap 16 hi) 32) (ash (wrap 16 (+ ix 1)) 16) next))
                           (t (logior (logand e #x0000FFFFFFFF0000) next)))))))))
(def-tc-ix (ixmax :s >) (ixmax-u :u >) (ixmin :s <) (ixmin-u :u <))

;;; ---- Stepped division ------------------------------------------------------

(defun tc-dvstep (e b)
  "DVSTEP: eight steps of the signed division of E's quotient and remainder by B."
  (declare (type (unsigned-byte 64) e) (type (unsigned-byte 32) b))
  (let* ((neg (bit-at e 63)) (qneg (logxor neg (bit-at b 31)))
         (addend (if (= qneg 1) b (wrap 32 (- b)))) (q (wrap 32 e)) (r (bit-field e 32 32)))
    (declare (type (unsigned-byte 1) neg qneg) (type (unsigned-byte 32) addend q r))
    (dotimes (i 8)
      (setq r (wrap 32 (logior (ash r 1) (bit-at q 31)))
            q (wrap 32 (ash q 1)))
      (let ((tmp (wrap 32 (+ r addend))))
        (declare (type (unsigned-byte 32) tmp))
        (if (= (bit-at tmp 31) neg)
            (setq r tmp q (logior q (logxor qneg 1)))
            (setq q (logior q qneg)))))
    (logior (ash r 32) q)))

(defun tc-dvstep-u (e b)
  (declare (type (unsigned-byte 64) e) (type (unsigned-byte 32) b))
  (let ((q (wrap 32 e)) (r (bit-field e 32 32)))
    (declare (type (unsigned-byte 32) q r))
    (dotimes (i 8)
      (setq r (wrap 32 (logior (ash r 1) (bit-at q 31)))
            q (wrap 32 (ash q 1)))
      (when (>= r b)
        (setq r (- r b) q (logior q 1))))
    (logior (ash r 32) q)))

(deftricore rrr.dvstep   (:doc "DVSTEP E[c], E[d], D[b]")   (set-e d (tc-dvstep (ge s3) (gd s2))))
(deftricore rrr.dvstep-u (:doc "DVSTEP.U E[c], E[d], D[b]") (set-e d (tc-dvstep-u (ge s3) (gd s2))))
(deftricore rrr.dvadj    (:doc "DVADJ E[c], E[d], D[b]")
  (let* ((e (ge s3)) (b (gd s2)) (r (bit-field e 32 32)) (neg (bit-at e 63))
         (qneg (logxor neg (bit-at b 31)))
         (eq-pos (logand neg (b2i (= r b))))
         (eq-neg (logand neg (b2i (= r (wrap 32 (- b))))))
         (q (wrap 32 (+ e (logior (logand qneg (logxor eq-neg 1)) eq-pos)))))
    (declare (type (unsigned-byte 64) e) (type (unsigned-byte 32) b r q)
             (type (unsigned-byte 1) neg qneg eq-pos eq-neg))
    (set-e d (logior (ash (if (= (logior eq-pos eq-neg) 1) 0 r) 32) q))))

;;; ---- PACK and UNPACK: a binary32 value and its parts -----------------------

(deftricore rrr.pack (:doc "PACK D[c], E[d], D[a]")
  (let* ((e (ge s3)) (m (wrap 32 e)) (x (sext 32 (bit-field e 32 32)))
         (sign (logand (gd s1) #x80000000))
         (rnd (logand (bit-at m 7) (b2i (/= 0 (logior (logand m #x17F) (tc-psw-c)))))))
    (declare (type (unsigned-byte 64) e) (type (unsigned-byte 32) m sign) (type (signed-byte 32) x)
             (type (unsigned-byte 1) rnd))
    (set-d d (logior sign
                     (cond ((and (= (bit-at m 31) 0) (= x 255)) (logior #x7F800000 (bit-field m 8 23)))
                           ((and (= (bit-at m 31) 1) (>= x 127)) #x7F800000)
                           ((and (= (bit-at m 31) 1) (<= x -128)) 0)
                           ((= m 0) 0)
                           (t (logand (+ (logior (if (= (bit-at m 31) 0) 0 (ash (logand (+ x 128) 255) 23))
                                                 (bit-field m 8 23))
                                         rnd)
                                      #x7FFFFFFF)))))))

(deftricore rr.unpack (:doc "UNPACK E[c], D[a]")
  (let* ((a (gd s1)) (x (bit-field a 23 8)) (f (ash (logand a #x7FFFFF) 7)))
    (declare (type (unsigned-byte 32) a f) (type (unsigned-byte 8) x))
    (set-e d (logior (ash (wrap 32 (cond ((= x 255) 255) ((/= x 0) (- x 127)) ((= f 0) -127) (t -126))) 32)
                     (if (or (= x 0) (= x 255)) f (logior f #x40000000))))))

;;; ---- CRC -------------------------------------------------------------------
;;;
;;; The three CRC32 instructions are the reflected CRC-32 of D[b] over the bytes of D[a], inverted before
;;; and after: CRC32B.W (CRC32 on TC1.6.1) takes the most significant byte first.

(defmacro def-tc-crc32 (&rest specs)
  `(progn
     ,@(loop for (name since val bits) in specs
             collect `(deftricore ,name (:since ,since) (:doc ,(format nil "~A D[c], D[b], D[a]" name))
                        (let ((a (gd s1)))
                          (set-d d (tc-not (crc32-le (tc-not (gd s2)) ,val ,bits #xEDB88320))))))))
(def-tc-crc32
  (rr.crc32    :tc161 (logior (bit-field a 24 8) (ash (bit-field a 16 8) 8) (ash (bit-field a 8 8) 16)
                              (ash (bit-field a 0 8) 24))
               32)
  (rr.crc32l-w :tc162 a 32)
  (rr.crc32-b  :tc162 (logand a 255) 8))

(deftricore rrr.crcn (:since :tc162) (:doc "CRCN D[c], D[d], D[a], D[b]")
  ;; one bit of the M data bits a step: the remainder's top bit and the data bit decide the subtraction
  (let* ((ctl (gd s1)) (n (+ (bit-field ctl 12 4) 1)) (m (+ (logand ctl 7) 1))
         (ones (- (ash 1 n) 1)) (gen (logand (ash ctl -16) ones)) (data (gd s2))
         (inv (if (= (bit-at ctl 9) 1) ones 0))
         (crc (logand (logxor (gd s3) inv) ones)))
    (declare (type (unsigned-byte 32) ctl ones gen data inv crc) (type (unsigned-byte 8) n m))
    (dotimes (i m)
      (let ((top (logxor (bit-at crc (- n 1))
                         (bit-at data (if (= (bit-at ctl 8) 1) i (- m 1 i))))))
        (declare (type (unsigned-byte 1) top))
        (setq crc (logxor (logand (ash crc 1) ones) (if (= top 1) gen 0)))))
    (set-d d (logxor crc inv))))
