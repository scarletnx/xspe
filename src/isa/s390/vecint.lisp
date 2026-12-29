;;;; vecint.lisp - z/Architecture vector integer instructions: add to multiply and divide, shifts, sums, tests, GF(2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 22 ("Vector Integer Instructions"); QEMU's
;;;; vec_int_helper.c and translate_vx.c.inc ([QEMUS390V]) were read as the second
;;;; source. The operands, WITH-ES and the DEF-V forms are vec.lisp's. The
;;;; bit-by-bit shifts take each byte's own amount (vector-enhancements
;;;; facility 2), which is the older single amount when the bytes agree.

(in-package :isa.s390)

;;; ---- Logic ------------------------------------------------------------------

(defmacro def-vlogic (name doc expr)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 128) a b))
       (vout r1 ,expr))))
(def-vlogic vn "Vector AND" (logand a b))
(def-vlogic vnc "Vector AND with Complement" (logand a (logxor b (ones 128))))
(def-vlogic vo "Vector OR" (logior a b))
(def-vlogic voc "Vector OR with Complement" (logior a (logxor b (ones 128))))
(def-vlogic vx "Vector Exclusive OR" (logxor a b))
(def-vlogic vno "Vector NOR" (logxor (logior a b) (ones 128)))
(def-vlogic vnn "Vector NAND" (logxor (logand a b) (ones 128)))
(def-vlogic vnx "Vector Not Exclusive OR" (logxor (logxor a b) (ones 128)))

;; any function of three bits: the bits of V2, V3 and V4 number a bit of I5, from its left end
(def-vector veval "Vector Evaluate"
  (let ((a (vin r2)) (b (vin r3)) (c (vin r4)) (r 0))
    (declare (type (unsigned-byte 128) a b c r))
    (dotimes (k 8)
      (when (= (bit-at i4 (- 7 k)) 1)
        (setq r (logior r (logand (logxor a (if (= (bit-at k 2) 1) 0 (ones 128)))
                                  (logxor b (if (= (bit-at k 1) 1) 0 (ones 128)))
                                  (logxor c (if (= (bit-at k 0) 1) 0 (ones 128))))))))
    (vout r1 r)))

;;; ---- Add, subtract, average -----------------------------------------------------

(def-vvv va m7 (0 1 2 3 4) "Vector Add" (+ (el %w a i) (el %w b i)))
(def-vvv vs m7 (0 1 2 3 4) "Vector Subtract" (- (el %w a i) (el %w b i)))
(def-vvv vacc m7 (0 1 2 3 4) "Vector Add Compute Carry" (carry-out %w (el %w a i) (el %w b i)))
(def-vvv vscbi m7 (0 1 2 3 4) "Vector Subtract Compute Borrow Indication" (b2i (>= (el %w a i) (el %w b i))))

;; 128 bits with a carry in, the rightmost bit of V4; a subtract adds the complement
(defmacro def-carry (name doc complement carry)
  `(def-vector ,name ,doc
     (spec-unless (= m4 4))
     (let* ((a (vin r2)) (b ,(if complement '(logxor (vin r3) (ones 128)) '(vin r3))) (c (bit-at (vin r4) 0))
            (s (wrap 128 (+ a b))) (r (wrap 128 (+ s c))))
       (declare (type (unsigned-byte 128) a b s r) (type (unsigned-byte 1) c))
       (vout r1 ,(if carry '(logior (b2i (< s a)) (b2i (< r s))) 'r)))))
(def-carry vac "Vector Add with Carry" nil nil)
(def-carry vaccc "Vector Add with Carry Compute Carry" nil t)
(def-carry vsbi "Vector Subtract with Borrow Indication" t nil)
(def-carry vsbcbi "Vector Subtract with Borrow Compute Borrow Indication" t t)

;; (A + B + 1) / 2 with no loss at any width: the bits both have, half of those one has, rounded up
(defmacro def-average (name doc signed)
  `(def-vvv ,name m7 (0 1 2 3 4) ,doc
     (let* ((flip ,(if signed '(ash 1 %t) 0)) (x (logxor (el %w a i) flip)) (y (logxor (el %w b i) flip)))
       (declare (type (unsigned-byte %w) x y))
       (logxor (- (logior x y) (ash (logxor x y) -1)) flip))))
(def-average vavg "Vector Average" t)
(def-average vavgl "Vector Average Logical" nil)

(def-vector vcksm "Vector Checksum"
  (let ((a (vin r2)) (s (el 32 (vin r3) 1)))
    (declare (type (unsigned-byte 128) a) (type (unsigned-byte 64) s))
    (dotimes (i 4) (setq s (wrap 64 (+ s (el 32 a i)))))
    (setq s (+ (wrap 32 s) (ash s -32)))
    (setq s (+ (wrap 32 s) (ash s -32)))
    (vout r1 (ash (wrap 32 s) 64))))

;;; ---- Compare, minimum, maximum, sign ------------------------------------------------

;; one element: the rightmost of the leftmost doubleword, or the quadword
(defmacro def-element-compare (name doc get)
  `(def-vector ,name ,doc
     (let ((a (vin r1)) (b (vin r2)))
       (declare (type (unsigned-byte 128) a b))
       (with-es (m7 0 1 2 3 4)
         (let* ((k (if (= %w 128) 0 (- (floor 64 %w) 1))) (x (,get %w a k)) (y (,get %w b k)))
           (declare (type (unsigned-byte 3) k))
           (set-cc (cond ((= x y) 0) ((< x y) 1) (t 2))))))))
(def-element-compare vec "Vector Element Compare" sel)
(def-element-compare vecl "Vector Element Compare Logical" el)

;; element masks; the condition code, when M5's bit 3 is one: 0 all true, 1 some, 3 none
(defmacro def-mask-compare (name doc test)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 128) a b))
       (with-es (m7 0 1 2 3 4)
         (let ((r (vlanes-be %w (i) (if ,test %m 0))))
           (declare (type (unsigned-byte 128) r))
           (vout r1 r)
           (when (= (logand m5 1) 1) (set-cc (cond ((= r (ones 128)) 0) ((= r 0) 3) (t 1)))))))))
(def-mask-compare vceq "Vector Compare Equal" (= (el %w a i) (el %w b i)))
(def-mask-compare vch "Vector Compare High" (> (sel %w a i) (sel %w b i)))
(def-mask-compare vchl "Vector Compare High Logical" (> (el %w a i) (el %w b i)))

(def-vvv vmx m7 (0 1 2 3 4) "Vector Maximum" (if (> (sel %w a i) (sel %w b i)) (el %w a i) (el %w b i)))
(def-vvv vmxl m7 (0 1 2 3 4) "Vector Maximum Logical" (if (> (el %w a i) (el %w b i)) (el %w a i) (el %w b i)))
(def-vvv vmn m7 (0 1 2 3 4) "Vector Minimum" (if (< (sel %w a i) (sel %w b i)) (el %w a i) (el %w b i)))
(def-vvv vmnl m7 (0 1 2 3 4) "Vector Minimum Logical" (if (< (el %w a i) (el %w b i)) (el %w a i) (el %w b i)))
(def-vv vlc m7 (0 1 2 3 4) "Vector Load Complement" (wrap %w (- 0 (el %w a i))))
(def-vv vlp m7 (0 1 2 3 4) "Vector Load Positive"
  (if (= (bit-at (el %w a i) %t) 1) (wrap %w (- 0 (el %w a i))) (el %w a i)))

(def-vv vclz m7 (0 1 2 3 4) "Vector Count Leading Zeros" (clz %w (el %w a i)))
(def-vv vctz m7 (0 1 2 3 4) "Vector Count Trailing Zeros" (ctz %w (el %w a i)))
(def-vv vpopct m7 (0 1 2 3) "Vector Population Count" (popcnt %w (el %w a i)))

(def-vector vtm "Vector Test under Mask"
  (let* ((m (vin r2)) (x (logand (vin r1) m)))
    (declare (type (unsigned-byte 128) m x))
    (set-cc (cond ((= x 0) 0) ((= x m) 3) (t 1)))))

;;; ---- Multiply ---------------------------------------------------------------------------

(defun vec-umulh128 (a b c)
  "bits 128-255 of A B + C, unsigned"
  (declare (type (unsigned-byte 128) a b c))
  (wrap 128 (ash (wrap 256 (+ (wrap 256 (* a b)) c)) -128)))
(defun vec-smulh128 (a b c)
  "bits 128-255 of A B + C, each signed: the unsigned product's less the other factor for each negative one"
  (declare (type (unsigned-byte 128) a b c))
  (wrap 128 (- (vec-umulh128 a b c) (if (= (bit-at a 127) 1) b 0) (if (= (bit-at b 127) 1) a 0) (bit-at c 127))))

;; the right half and the left half of A B + C
(def-vvv vml m7 (0 1 2 3 4) "Vector Multiply Low" (* (el %w a i) (el %w b i)))
(def-vvvv vmal m4 (0 1 2 3 4) "Vector Multiply and Add Low" (+ (wrap %w (* (el %w a i) (el %w b i))) (el %w c i)))
(defmacro def-multiply-high (name doc add get wide)
  (let ((es (if add 'm4 'm7)))
    `(def-vector ,name ,doc
       (let ((a (vin r2)) (b (vin r3)) (c ,(if add '(vin r4) 0)))
         (declare (type (unsigned-byte 128) a b c) (ignorable c))
         (if (= ,es 4)
             (vout r1 (,wide a b c))
             (with-es (,es 0 1 2 3)
               (vout r1 (vlanes-be %w (i) (ash (+ (* (,get %w a i) (,get %w b i)) (,get %w c i)) (- %w))))))))))
(def-multiply-high vmh "Vector Multiply High" nil sel vec-smulh128)
(def-multiply-high vmlh "Vector Multiply Logical High" nil el vec-umulh128)
(def-multiply-high vmah "Vector Multiply and Add High" t sel vec-smulh128)
(def-multiply-high vmalh "Vector Multiply and Add Logical High" t el vec-umulh128)

;; the whole products of the even or the odd elements, added to V4's elements of twice the width
(defmacro def-multiply-wide (name doc add odd get)
  `(,(if add 'def-vvvv-wide 'def-vvv-wide) ,name ,doc
    (+ (* (,get %w a (+ (* 2 i) ,odd)) (,get %w b (+ (* 2 i) ,odd))) ,(if add '(el %2w c i) 0))))
(defmacro def-vvv-wide (name doc expr)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 128) a b))
       (with-es (m7 0 1 2 3) (vout r1 (vlanes-be %2w (i) (wrap %2w ,(second expr))))))))
(defmacro def-vvvv-wide (name doc expr)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)) (c (vin r4)))
       (declare (type (unsigned-byte 128) a b c))
       (with-es (m4 0 1 2 3)
         (vout r1 (vlanes-be %2w (i) (wrap %2w (+ (wrap %2w ,(second expr)) ,(third expr)))))))))
(def-multiply-wide vme "Vector Multiply Even" nil 0 sel)
(def-multiply-wide vmle "Vector Multiply Logical Even" nil 0 el)
(def-multiply-wide vmo "Vector Multiply Odd" nil 1 sel)
(def-multiply-wide vmlo "Vector Multiply Logical Odd" nil 1 el)
(def-multiply-wide vmae "Vector Multiply and Add Even" t 0 sel)
(def-multiply-wide vmale "Vector Multiply and Add Logical Even" t 0 el)
(def-multiply-wide vmao "Vector Multiply and Add Odd" t 1 sel)
(def-multiply-wide vmalo "Vector Multiply and Add Logical Odd" t 1 el)

;; both doublewords' products, each doubled when its bit of M6 is one, and V4
(def-vector vmsl "Vector Multiply Sum Logical"
  (spec-unless (= m4 3))
  (let* ((a (vin r2)) (b (vin r3))
         (e (wrap 128 (* (el 64 a 0) (el 64 b 0)))) (o (wrap 128 (* (el 64 a 1) (el 64 b 1)))))
    (declare (type (unsigned-byte 128) a b e o))
    (vout r1 (+ (wrap 128 (+ (wrap 128 (ash e (bit-at m5 3))) (wrap 128 (ash o (bit-at m5 2))))) (vin r4)))))

;; products without carries: the sum of an even-odd pair's
(defun vec-clmul (a b n)
  "the carry-less product of the N-bit A and B, N <= 64"
  (declare (type (unsigned-byte 64) a b) (type (unsigned-byte 8) n))
  (let ((r 0))
    (declare (type (unsigned-byte 128) r))
    (dotimes (k n) (when (= (bit-at b k) 1) (setq r (logxor r (wrap 128 (ash a k))))))
    r))
(def-vector vgfm "Vector Galois Field Multiply Sum"
  (let ((a (vin r2)) (b (vin r3)))
    (declare (type (unsigned-byte 128) a b))
    (with-es (m7 0 1 2 3)
      (vout r1 (vlanes-be %2w (i) (logxor (vec-clmul (el %w a (* 2 i)) (el %w b (* 2 i)) %w)
                                          (vec-clmul (el %w a (+ (* 2 i) 1)) (el %w b (+ (* 2 i) 1)) %w)))))))
(def-vector vgfma "Vector Galois Field Multiply Sum and Accumulate"
  (let ((a (vin r2)) (b (vin r3)) (c (vin r4)))
    (declare (type (unsigned-byte 128) a b c))
    (with-es (m4 0 1 2 3)
      (vout r1 (vlanes-be %2w (i) (logxor (vec-clmul (el %w a (* 2 i)) (el %w b (* 2 i)) %w)
                                          (vec-clmul (el %w a (+ (* 2 i) 1)) (el %w b (+ (* 2 i) 1)) %w)
                                          (el %2w c i)))))))

;;; ---- Divide and remainder ----------------------------------------------------------------

;; A zero divisor, and for the signed quotient the most negative number by minus one: with M5's bit 0 (IDC) zero an
;; integer-divide exception that names the leftmost such element, the instruction suppressed; with it one a zero.
;; The signed forms divide the magnitudes: the quotient is truncated, the remainder has the dividend's sign.
(defmacro def-divide (name doc signed remainder)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)) (r 0))
       (declare (type (unsigned-byte 128) a b r))
       (with-es (m7 2 3 4)
         (progn
           (dotimes (i %n)
             (let* ((x (el %w a i)) (y (el %w b i))
                    (bad (or (= y 0) ,@(when (and signed (not remainder)) '((and (= x (ash 1 %t)) (= y %m)))))))
               (declare (type (unsigned-byte %w) x y))
               (when (and bad (= (bit-at m6 3) 0)) (raise-vector i 8))
               (unless bad
                 ,(if signed
                      `(let* ((nx (bit-at x %t)) (ny (bit-at y %t))
                              (mx (if (= nx 1) (wrap %w (- 0 x)) x)) (my (if (= ny 1) (wrap %w (- 0 y)) y))
                              (m (,(if remainder 'rem 'floor) mx my)))
                         (declare (type (unsigned-byte %w) mx my m) (type (unsigned-byte 1) nx ny) (ignorable ny))
                         (setq r (set-el %w r i (if (= ,(if remainder 'nx '(logxor nx ny)) 1) (wrap %w (- 0 m)) m))))
                      `(let ((m (,(if remainder 'rem 'floor) x y)))
                         (declare (type (unsigned-byte %w) m))
                         (setq r (set-el %w r i m)))))))
           (vout r1 r))))))
(def-divide vd "Vector Divide" t nil)
(def-divide vdl "Vector Divide Logical" nil nil)
(def-divide vr "Vector Remainder" t t)
(def-divide vrl "Vector Remainder Logical" nil t)

;;; ---- Element shifts and rotates -----------------------------------------------------------

;; NAME by each element of V3, NAME2 by the second-operand address, both modulo the element's bits
(defmacro def-element-shift (by-vector by-address doc expr)
  `(progn
     (def-vector ,by-vector ,(format nil "Vector Element ~A Vector" doc)
       (let ((a (vin r2)) (b (vin r3)))
         (declare (type (unsigned-byte 128) a b))
         (with-es (m7 0 1 2 3)
           (vout r1 (vlanes-be %w (i) (let ((s (logand (el %w b i) %t))) (declare (type (unsigned-byte 6) s)) ,expr))))))
     (def-vector ,by-address ,(format nil "Vector Element ~A" doc)
       (let ((a (vin r2)) (n (wrap 6 (ea-bd b1 d1))))
         (declare (type (unsigned-byte 128) a) (type (unsigned-byte 6) n))
         (with-es (m7 0 1 2 3)
           (let ((s (logand n %t))) (declare (type (unsigned-byte 6) s)) (vout r1 (vlanes-be %w (i) ,expr))))))))
(def-element-shift veslv vesl "Shift Left" (wrap %w (ash (el %w a i) s)))
(def-element-shift vesrlv vesrl "Shift Right Logical" (ash (el %w a i) (- s)))
(def-element-shift vesrav vesra "Shift Right Arithmetic" (ash (sel %w a i) (- s)))
(def-element-shift verllv verll "Rotate Left Logical" (rotl %w (el %w a i) s))
(def-vector verim "Vector Element Rotate and Insert under Mask"
  (let ((d (vin r1)) (a (vin r2)) (m (vin r3)))
    (declare (type (unsigned-byte 128) d a m))
    (with-es (m7 0 1 2 3)
      (let ((s (logand i4 %t)))
        (declare (type (unsigned-byte 6) s))
        (vout r1 (logior (logand (vlanes-be %w (i) (rotl %w (el %w a i) s)) m) (logand d (logxor m (ones 128)))))))))

;;; ---- Shifts of the whole register -----------------------------------------------------------

;; by bits: byte I moves by bits 5-7 of byte I of V3; the bits that come in are the next byte's, or at the end zeros
;; (VSL, VSRL) or the sign (VSRA)
(def-vector vsl "Vector Shift Left"
  (let ((a (vin r2)) (b (vin r3)))
    (declare (type (unsigned-byte 128) a b))
    (vout r1 (vlanes-be 8 (i) (ash (logior (ash (el 8 a i) 8) (if (= i 15) 0 (el 8 a (logand (+ i 1) 15))))
                                   (- (wrap 3 (el 8 b i)) 8))))))
(defmacro def-shift-right (name doc left)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 128) a b))
       (vout r1 (vlanes-be 8 (i) (ash (logior (ash (if (= i 0) ,left (el 8 a (logand (- i 1) 15))) 8) (el 8 a i))
                                      (- (wrap 3 (el 8 b i)))))))))
(def-shift-right vsrl "Vector Shift Right Logical" 0)
(def-shift-right vsra "Vector Shift Right Arithmetic" (if (= (bit-at a 127) 1) #xFF 0))

;; by bytes: bits 1-4 of byte 7 of V3
(defmacro byte-amount () '(* 8 (bit-field (el 8 (vin r3) 7) 3 4)))
(def-vector vslb "Vector Shift Left by Byte" (let ((s (byte-amount))) (vout r1 (ash (vin r2) s))))
(def-vector vsrlb "Vector Shift Right Logical by Byte" (let ((s (byte-amount))) (vout r1 (ash (vin r2) (- s)))))
(def-vector vsrab "Vector Shift Right Arithmetic by Byte" (let ((s (byte-amount))) (vout r1 (ash (sext 128 (vin r2)) (- s)))))

(defun vec-funnel (a b n)
  "128 bits from bit N, 0-127 counted from the left, of A followed by B"
  (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 7) n))
  (if (= n 0) a (wrap 128 (logior (wrap 128 (ash a n)) (ash b (- n 128))))))
;; I4's bits 0-3 should be zero for VSLDB, its result else unpredictable: they are ignored
(def-vector vsldb "Vector Shift Left Double by Byte" (vout r1 (vec-funnel (vin r2) (vin r3) (* 8 (logand i4 15)))))
(def-vector vsld "Vector Shift Left Double by Bit"
  (spec-unless (< i4 8))
  (vout r1 (vec-funnel (vin r2) (vin r3) (wrap 7 i4))))
(def-vector vsrd "Vector Shift Right Double by Bit"
  (spec-unless (< i4 8))
  (vout r1 (if (= i4 0) (vin r3) (vec-funnel (vin r2) (vin r3) (wrap 7 (- 128 i4))))))

;;; ---- Sums across ------------------------------------------------------------------------------

;; each total: V2's elements within one element of the TO width, and the rightmost of V3's there
(defmacro def-sum (name doc to valid)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 128) a b))
       (with-es (m7 ,@valid)
         (vout r1 (vlanes-be ,to (i)
                    (let ((s (wrap %w (el ,to b i))) (x (el ,to a i)))
                      (declare (type (unsigned-byte ,to) s x))
                      (dotimes (k (floor ,to %w)) (setq s (wrap ,to (+ s (wrap %w (ash x (- (* k %w))))))))
                      s)))))))
(def-sum vsum "Vector Sum across Word" 32 (0 1))
(def-sum vsumg "Vector Sum across Doubleword" 64 (1 2))
(def-sum vsumq "Vector Sum across Quadword" 128 (2 3))
