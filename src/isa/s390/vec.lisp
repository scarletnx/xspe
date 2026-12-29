;;;; vec.lisp - z/Architecture vector facility: the enablement check, operands, and the support instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 21 ("Vector Overview and Support Instructions") and
;;;; LOAD COUNT TO BLOCK BOUNDARY of chapter 7; QEMU's translate_vx.c.inc and
;;;; vec_helper.c ([QEMUS390V]) were read as the second source.
;;;;
;;;; A vector register is 128 bits, big-endian: element 0 is the leftmost, so
;;;; every lane here is LANE-BE. The register fields are four bits wide; the
;;;; field RXB gives each its fifth, leftmost bit by the field's place in the
;;;; instruction (21-3): RXB's bit 0 (value 8) the field at bits 8-11, bit 1
;;;; (4) that at 12-15, bit 2 (2) that at 16-19, bit 3 (1) that at 32-35.
;;;; The generated encodings name a field by its place (r1 or x2, r2, r3, r4),
;;;; so VIN and VOUT read a register by its field's name.
;;;;
;;;; Where the manual calls a result unpredictable (the elements that a
;;;; single-element control leaves out, the bytes that VLBB does not load, a
;;;; VLGV index past the last element) the description gives one fixed result:
;;;; zeros, or the index modulo the number of elements.

(in-package :isa.s390)

(defconstant +refused-nnpa+ 2 "a function of NNPA that is not described (vecnnp.lisp)")
(defconstant +refused-nnp-tiny+ 3 "a conversion to NNP-data-type 1 of a number below its smallest (vecnnp.lisp)")

;;; ---- Enablement and exceptions ----------------------------------------------

;; A data or vector-processing exception's code goes into byte 2 of the FPC
;; when the AFP-register control (CR0 bit 45) is one ([ZPOP] 6-17, 6-20)
(defmacro set-dxc (code)
  `(when (= (bit-at (aref (s390-cr cpu) 0) 18) 1)
     (setf (s390-fpc cpu) (logior (logand (s390-fpc cpu) #xFFFF00FF) (ash (wrap 8 ,code) 8)))))

(defmacro raise-data (dxc) "a data exception with the code DXC" `(progn (set-dxc ,dxc) (raise :data)))

(defmacro raise-vector (vix vic)
  "a vector-processing exception: VIX the element's index, VIC the kind (1 invalid, 2 division by zero, 3 overflow,
   4 underflow, 5 inexact, 8 integer divide) ([ZPOP] 6-20)"
  `(progn (set-dxc (logior (ash ,vix 4) ,vic)) (raise :vector-processing)))

(defmacro vec-on ()
  "the vector-enablement control, CR0 bit 46: zero is a data exception with DXC FE ([ZPOP] 21-2). With bit 45 zero
   and bit 46 one the manual leaves it open whether the exception is taken; it is not"
  `(when (= (bit-at (aref (s390-cr cpu) 0) 17) 0) (raise-data #xFE)))

(defmacro spec-unless (test) "a specification exception unless TEST" `(unless ,test (raise :specification)))

(defmacro def-vector (name doc &body body)
  "vector instruction NAME of z/Architecture: BODY after the enablement check"
  `(defs390 ,name (:since :zarch) (:doc ,doc) (vec-on) ,@body))

;;; ---- Operands -----------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vec-number (field)
    "the form of the register number, 0-31, of FIELD: r1 r2 x2 r3 r4"
    (let ((bit (cdr (assoc (symbol-name field) '(("R1" . 3) ("R2" . 2) ("X2" . 2) ("R3" . 1) ("R4" . 0))
                           :test #'string=))))
      (unless bit (error "~S is no vector register field" field))
      `(logior ,field (ash (bit-at rxb ,bit) 4)))))

(defmacro vnum (field) (vec-number field))
(defmacro vin (field) "the vector register that FIELD names" `(vr128 ,(vec-number field)))
(defmacro vout (field v) "V into the vector register that FIELD names" `(set-vr128 ,(vec-number field) (wrap 128 ,v)))

;; BODY once for each element size of VALID (ES codes 0 byte, 1 halfword, 2 word, 3 doubleword, 4 quadword), the
;; others a specification exception. In BODY %W is the width, %N the number of elements, %2W and %H the double and
;; the half width, %M the element of ones, %T the index of the sign bit: constants, so each size is its own lane map.
(defmacro with-es ((es &rest valid) &body body)
  `(case ,es
     ,@(loop for e in valid
             for w = (ash 8 e)
             collect `(,e (progn ,@(sublis `((%w . ,w) (%n . ,(floor 128 w)) (%2w . ,(* 2 w)) (%h . ,(floor w 2))
                                             (%m . ,(1- (ash 1 w))) (%t . ,(1- w)) (%n/2 . ,(floor 64 w)))
                                           body))))
     (t (raise :specification))))

(defmacro el (w v i) "element I of V, W bits, unsigned; a quadword is V" (if (= w 128) v `(lane-be ,w ,v ,i)))
(defmacro set-el (w v i x) "V with X as element I" (if (= w 128) x `(set-lane-be ,w ,v ,i ,x)))
(defmacro sel (w v i) "element I of V, W bits, signed" `(sext ,w (el ,w ,v ,i)))

;; V1's lanes from V2's (and V3's and V4's), the operands read whole before the write
(defmacro def-vv (name es-form valid doc expr)
  "NAME: element I of V1 is EXPR of A = V2"
  `(def-vector ,name ,doc
     (let ((a (vin r2)))
       (declare (type (unsigned-byte 128) a))
       (with-es (,es-form ,@valid) (vout r1 (vlanes-be %w (i) ,expr))))))
(defmacro def-vvv (name es-form valid doc expr)
  "NAME: element I of V1 is EXPR of A = V2 and B = V3"
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 128) a b))
       (with-es (,es-form ,@valid) (vout r1 (vlanes-be %w (i) ,expr))))))
(defmacro def-vvvv (name es-form valid doc expr)
  "NAME: element I of V1 is EXPR of A = V2, B = V3 and C = V4"
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)) (c (vin r4)))
       (declare (type (unsigned-byte 128) a b c))
       (with-es (,es-form ,@valid) (vout r1 (vlanes-be %w (i) ,expr))))))

;; bytes FIRST.. of A as the leftmost LEN bytes of 16, zeros to the right (LEN <= 16), and the reverse
(defmacro fetch-left (a len)
  (let ((av (gensym "A")) (n (gensym "N")))
    `(let ((,av ,a) (,n ,len))
       (probe-fetch ,av ,n)
       (wrap 128 (ash (dec-fetch ,av ,n) (* 8 (- 16 ,n)))))))
(defmacro store-left (a len v)
  (let ((n (gensym "N")))
    `(let ((,n ,len)) (dec-store ,a ,n (ash ,v (- (* 8 (- 16 ,n))))))))

;;; ---- LOAD COUNT TO BLOCK BOUNDARY (chapter 7: not a vector instruction, no enablement) ----

(defs390 lcbb (:since :zarch) (:doc "Load Count to Block Boundary [ZPOP] 7-311")
  (spec-unless (<= m7 6))
  (let* ((a (ea-xbd x2 b1 d1)) (size (ash 64 m7))
         (left (- size (logand (wrap 16 a) (- size 1)))) (n (min left 16)))
    (declare (type (unsigned-byte 16) size left n))
    (set-g32 r1 n)
    (set-cc (if (= n 16) 0 3))))

;;; ---- Whole registers, elements, immediates --------------------------------------

;; M3 (M4 for the multiples) is an alignment hint, which changes no result
(def-vector vlr "Vector Load" (vout r1 (vin r2)))
(def-vector vl "Vector Load" (vout r1 (mem 128 (ea-xbd x2 b1 d1))))
(def-vector vst "Vector Store" (set-mem 128 (ea-xbd x2 b1 d1) (vin r1)))

(defmacro vec-multiple (&body body)
  "BODY for each K of the registers N1 + K from V1 to V3, at most 16, else a specification exception; A the storage"
  `(let* ((n1 (vnum r1)) (n3 (vnum r2)) (a (ea-bd b1 d1)))
     (declare (type (unsigned-byte 5) n1 n3))
     (spec-unless (and (>= n3 n1) (< (- n3 n1) 16)))
     ,@body))
(def-vector vlm "Vector Load Multiple"
  (vec-multiple
   (probe-fetch a (* 16 (+ (- n3 n1) 1)))
   (dotimes (k (+ (- n3 n1) 1)) (set-vr128 (+ n1 k) (mem 128 (dec-addr a (* 16 k)))))))
(def-vector vstm "Vector Store Multiple"
  (vec-multiple
   (probe-store a (* 16 (+ (- n3 n1) 1)))
   (dotimes (k (+ (- n3 n1) 1)) (set-mem 128 (dec-addr a (* 16 k)) (vr128 (+ n1 k))))))

;; one element: M3 past the last is a specification exception; SWAP is the byte order of the forms of enhancements 2
(defmacro def-element (load store w doc &optional swap)
  (let ((v (if swap `(bswap ,w (mem ,w (ea-xbd x2 b1 d1))) `(mem ,w (ea-xbd x2 b1 d1))))
        (e `(el ,w (vin r1) m7)))
    `(progn
       (def-vector ,load ,(format nil "Vector Load ~A" doc)
         ,@(when (> w 8) `((spec-unless (< m7 ,(floor 128 w)))))
         (vout r1 (set-lane-be ,w (vin r1) m7 ,v)))
       (def-vector ,store ,(format nil "Vector Store ~A" doc)
         ,@(when (> w 8) `((spec-unless (< m7 ,(floor 128 w)))))
         (set-mem ,w (ea-xbd x2 b1 d1) ,(if swap `(bswap ,w ,e) e))))))
(def-element vleb vsteb 8 "Element (8)")
(def-element vleh vsteh 16 "Element (16)")
(def-element vlef vstef 32 "Element (32)")
(def-element vleg vsteg 64 "Element (64)")
(def-element vlebrh vstebrh 16 "Byte Reversed Element (16)" t)
(def-element vlebrf vstebrf 32 "Byte Reversed Element (32)" t)
(def-element vlebrg vstebrg 64 "Byte Reversed Element (64)" t)

(defmacro def-element-imm (name w)
  "the sign-extended I2 (its rightmost byte for a byte) into the element M3"
  `(def-vector ,name ,(format nil "Vector Load Element Immediate (~D)" w)
     ,@(when (> w 8) `((spec-unless (< m7 ,(floor 128 w)))))
     (vout r1 (set-lane-be ,w (vin r1) m7 (wrap ,w (sext 16 i2))))))
(def-element-imm vleib 8)
(def-element-imm vleih 16)
(def-element-imm vleif 32)
(def-element-imm vleig 64)

(def-vector vgbm "Vector Generate Byte Mask" (vout r1 (vlanes-be 8 (i) (if (= (bit-at i2 (- 15 i)) 1) #xFF 0))))
;; ones from bit I2 to bit I3 of each element, around its end when I2 is greater; only the bits of I2 and I3 that
;; number an element's bits count
(def-vector vgm "Vector Generate Mask"
  (with-es (m7 0 1 2 3)
    (let* ((from (logand i3 %t)) (to (logand i4 %t))
           (left (ash %m (- from)))            ; ones from bit FROM to the right end
           (right (wrap %w (ash %m (- %t to)))) ; ones from the left end to bit TO
           (e (if (<= from to) (logand left right) (logior left right))))
      (declare (type (unsigned-byte %w) left right e))
      (vout r1 (vsplat %w e)))))
(def-vector vrepi "Vector Replicate Immediate"
  (with-es (m7 0 1 2 3) (let ((x (wrap %w (sext 16 i2)))) (declare (type (unsigned-byte %w) x)) (vout r1 (vsplat %w x)))))
(def-vector vrep "Vector Replicate"
  (with-es (m7 0 1 2 3)
    (progn (spec-unless (< i2 %n))
           (let ((x (el %w (vin r2) (wrap 4 i2)))) (declare (type (unsigned-byte %w) x)) (vout r1 (vsplat %w x))))))
(def-vector vlrep "Vector Load and Replicate"
  (with-es (m7 0 1 2 3)
    (let ((x (mem %w (ea-xbd x2 b1 d1)))) (declare (type (unsigned-byte %w) x)) (vout r1 (vsplat %w x)))))
(def-vector vlbrrep "Vector Load Byte Reversed Element and Replicate"
  (with-es (m7 1 2 3)
    (let ((x (bswap %w (mem %w (ea-xbd x2 b1 d1))))) (declare (type (unsigned-byte %w) x)) (vout r1 (vsplat %w x)))))

;; an element at the right end of the leftmost doubleword, zeros elsewhere; M3 6 puts a word into element 0
(defmacro def-load-zero (name doc valid swap)
  (flet ((get (w) (if swap `(bswap ,w (mem ,w (ea-xbd x2 b1 d1))) `(mem ,w (ea-xbd x2 b1 d1)))))
    `(def-vector ,name ,doc
       (case m7
         ,@(loop for e in valid collect `(,e (vout r1 (ash ,(get (ash 8 e)) 64))))
         (6 (vout r1 (ash ,(get 32) 96)))
         (t (raise :specification))))))
(def-load-zero vllez "Vector Load Logical Element and Zero" (0 1 2 3) nil)
(def-load-zero vllebrz "Vector Load Byte Reversed Element and Zero" (1 2 3) t)

;; the elements in storage byte-reversed (VLBR, VSTBR) or in reversed order (VLER, VSTER); a quadword's bytes too
(defmacro byte-reversed (w v) `(vlanes-be ,w (i) (bswap ,w (el ,w ,v i))))
(defmacro element-reversed (w v) `(vlanes-be ,w (i) (el ,w ,v (- ,(1- (floor 128 w)) i))))
(defun vec-bswap128 (v)
  "the 16 bytes of V reversed"
  (declare (type (unsigned-byte 128) v))
  (wrap 128 (logior (ash (bswap 64 (wrap 64 v)) 64) (bswap 64 (wrap 64 (ash v -64))))))
(def-vector vlbr "Vector Load Byte Reversed Elements"
  (let ((v (mem 128 (ea-xbd x2 b1 d1))))
    (declare (type (unsigned-byte 128) v))
    (if (= m7 4) (vout r1 (vec-bswap128 v)) (with-es (m7 1 2 3) (vout r1 (byte-reversed %w v))))))
(def-vector vstbr "Vector Store Byte Reversed Elements"
  (let ((v (vin r1)))
    (declare (type (unsigned-byte 128) v))
    (if (= m7 4)
        (set-mem 128 (ea-xbd x2 b1 d1) (vec-bswap128 v))
        (with-es (m7 1 2 3) (set-mem 128 (ea-xbd x2 b1 d1) (byte-reversed %w v))))))
(def-vector vler "Vector Load Elements Reversed"
  (let ((v (mem 128 (ea-xbd x2 b1 d1))))
    (declare (type (unsigned-byte 128) v))
    (with-es (m7 1 2 3) (vout r1 (element-reversed %w v)))))
(def-vector vster "Vector Store Elements Reversed"
  (let ((v (vin r1)))
    (declare (type (unsigned-byte 128) v))
    (with-es (m7 1 2 3) (set-mem 128 (ea-xbd x2 b1 d1) (element-reversed %w v)))))

;; a GPR and an element, the index the second-operand address
(def-vector vlgv "Vector Load GR from VR Element"
  (let ((v (vin r2)) (k (wrap 4 (ea-bd b1 d1))))
    (declare (type (unsigned-byte 128) v) (type (unsigned-byte 4) k))
    (with-es (m7 0 1 2 3) (set-g64 r1 (el %w v (logand k (- %n 1)))))))
(def-vector vlvg "Vector Load VR Element from GR"
  (let ((v (vin r1)) (k (wrap 4 (ea-bd b1 d1))))
    (declare (type (unsigned-byte 128) v) (type (unsigned-byte 4) k))
    (with-es (m7 0 1 2 3) (vout r1 (set-lane-be %w v (logand k (- %n 1)) (wrap %w (g64 r2)))))))
(def-vector vlvgp "Vector Load VR from GRs Disjoint" (vout r1 (logior (ash (g64 r2) 64) (g64 r3))))

;;; ---- Gather and scatter -----------------------------------------------------------

;; the address: element M3 of the index vector V2, unsigned, base and displacement
(defmacro def-gather (gather scatter w)
  `(progn
     (def-vector ,gather ,(format nil "Vector Gather Element (~D)" w)
       (spec-unless (< m7 ,(floor 128 w)))
       (vout r1 (set-lane-be ,w (vin r1) m7
                             (mem ,w (s390-mask-addr cpu (wrap 64 (+ (el ,w (vin x2) m7) (reg-or-0 b1) d1)))))))
     (def-vector ,scatter ,(format nil "Vector Scatter Element (~D)" w)
       (spec-unless (< m7 ,(floor 128 w)))
       (set-mem ,w (s390-mask-addr cpu (wrap 64 (+ (el ,w (vin x2) m7) (reg-or-0 b1) d1))) (el ,w (vin r1) m7)))))
(def-gather vgef vscef 32)
(def-gather vgeg vsceg 64)

;;; ---- Lengths ------------------------------------------------------------------------

;; the highest byte index in GR R3's bits 32-63, all 16 bytes from 15 up; no byte past the length is accessed
(defmacro gr-length () `(+ (min (g32 r2) 15) 1))
(def-vector vll "Vector Load with Length" (vout r1 (fetch-left (ea-bd b1 d1) (gr-length))))
(def-vector vstl "Vector Store with Length" (store-left (ea-bd b1 d1) (gr-length) (vin r1)))
(def-vector vlbb "Vector Load to Block Boundary"
  (spec-unless (<= m7 6))
  (let* ((a (ea-xbd x2 b1 d1)) (size (ash 64 m7)) (left (- size (logand (wrap 16 a) (- size 1)))))
    (declare (type (unsigned-byte 16) size left))
    (vout r1 (fetch-left a (min left 16)))))
;; the rightmost bytes: a packed decimal's (chapter 21, 21-12 and 21-29)
(defmacro right-fetch (len) `(let ((a (ea-bd b1 d1)) (n ,len)) (probe-fetch a n) (vout r4 (dec-fetch a n))))
(defmacro i3-length () `(progn (spec-unless (< i2 16)) (+ i2 1)))
(def-vector vlrlr "Vector Load Rightmost with Length" (right-fetch (gr-length)))
(def-vector vlrl "Vector Load Rightmost with Length (immediate)" (right-fetch (i3-length)))
(def-vector vstrlr "Vector Store Rightmost with Length" (dec-store (ea-bd b1 d1) (gr-length) (vin r4)))
(def-vector vstrl "Vector Store Rightmost with Length (immediate)" (dec-store (ea-bd b1 d1) (i3-length) (vin r4)))

;;; ---- Merge, pack, unpack, permute, select ---------------------------------------------

(def-vvv vmrh m7 (0 1 2 3) "Vector Merge High"
  (if (= (logand i 1) 0) (el %w a (ash i -1)) (el %w b (ash i -1))))
(def-vvv vmrl m7 (0 1 2 3) "Vector Merge Low"
  (if (= (logand i 1) 0) (el %w a (+ %n/2 (ash i -1))) (el %w b (+ %n/2 (ash i -1)))))

;; element I of the 2N elements of V2 followed by V3
(defmacro el2 (w a b i) `(if (< ,i ,(floor 128 w)) (el ,w ,a (logand ,i ,(1- (floor 128 w))))
                             (el ,w ,b (logand ,i ,(1- (floor 128 w))))))
(def-vector vpk "Vector Pack"
  (let ((a (vin r2)) (b (vin r3)))
    (declare (type (unsigned-byte 128) a b))
    (with-es (m7 1 2 3) (vout r1 (vlanes-be %h (i) (wrap %h (el2 %w a b i)))))))
;; saturation; the condition code, when M5's bit 3 is one: 0 none saturated, 1 some, 3 all
(defmacro def-pack-sat (name doc signed)
  `(def-vector ,name ,doc
     (let ((a (vin r2)) (b (vin r3)) (hits 0))
       (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 8) hits))
       (with-es (m7 1 2 3)
         (let ((r (vlanes-be %h (i)
                    ,(if signed
                         `(let ((x (sext %w (el2 %w a b i))))
                            (cond ((> x (- (ash 1 (- %h 1)) 1)) (- (ash 1 (- %h 1)) 1))
                                  ((< x (- (ash 1 (- %h 1)))) (ash 1 (- %h 1)))
                                  (t (wrap %h x))))
                         `(let ((x (el2 %w a b i))) (if (>= x (ash 1 %h)) (- (ash 1 %h) 1) x))))))
           (declare (type (unsigned-byte 128) r))
           (dotimes (k (* 2 %n))
             (when ,(if signed
                        `(/= (sext %w (el2 %w a b k)) (sext %h (el %h r k)))
                        `(/= (el2 %w a b k) (el %h r k)))
               (setq hits (+ hits 1))))
           (vout r1 r)
           (when (= (logand m5 1) 1) (set-cc (cond ((= hits 0) 0) ((= hits (* 2 %n)) 3) (t 1)))))))))
(def-pack-sat vpks "Vector Pack Saturate" t)
(def-pack-sat vpkls "Vector Pack Logical Saturate" nil)

(defmacro def-unpack (name doc low signed)
  `(def-vector ,name ,doc
     (let ((a (vin r2)))
       (declare (type (unsigned-byte 128) a))
       (with-es (m7 0 1 2 3)
         (vout r1 (vlanes-be %2w (i) (,(if signed 'sel 'el) %w a ,(if low `(+ %n/2 i) 'i))))))))
(def-unpack vuph "Vector Unpack High" nil t)
(def-unpack vuplh "Vector Unpack Logical High" nil nil)
(def-unpack vupl "Vector Unpack Low" t t)
(def-unpack vupll "Vector Unpack Logical Low" t nil)
(def-vector vseg "Vector Sign Extend to Doubleword"
  (let ((a (vin r2)))
    (declare (type (unsigned-byte 128) a))
    (with-es (m7 0 1 2) (vout r1 (vlanes-be 64 (i) (sext %w (wrap %w (el 64 a i))))))))

(def-vector vperm "Vector Permute"
  (let ((a (vin r2)) (b (vin r3)) (c (vin r4)))
    (declare (type (unsigned-byte 128) a b c))
    (vout r1 (vlanes-be 8 (i) (let ((k (wrap 5 (el 8 c i)))) (el2 8 a b k))))))
(def-vector vpdi "Vector Permute Doubleword Immediate"
  (vout r1 (logior (ash (el 64 (vin r2) (bit-at m7 2)) 64) (el 64 (vin r3) (bit-at m7 0)))))
(def-vector vsel "Vector Select"
  (let ((c (vin r4)))
    (declare (type (unsigned-byte 128) c))
    (vout r1 (logior (logand (vin r2) c) (logand (vin r3) (logxor c (ones 128)))))))
(def-vvvv vblend m4 (0 1 2 3 4) "Vector Blend" (if (= (bit-at (el %w c i) %t) 1) (el %w a i) (el %w b i)))

;; sixteen bits of V2, numbered from its left end, by the bytes of V3; 128-255 give zeros
(def-vector vbperm "Vector Bit Permute"
  (let ((a (vin r2)) (b (vin r3)) (r 0))
    (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 16) r))
    (dotimes (i 16)
      (let ((k (el 8 b i)))
        (declare (type (unsigned-byte 8) k))
        (setq r (wrap 16 (logior (ash r 1) (if (< k 128) (bit-at a (- 127 k)) 0))))))
    (vout r1 (ash r 64))))
;; the leftmost bits of V2, one for an element, made element masks
(def-vv vgem m7 (0 1 2 3 4) "Vector Generate Element Masks" (if (= (bit-at a (- 127 i)) 1) %m 0))
