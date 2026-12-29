;;;; sys.lisp - S/390 and z/Architecture system, program mask, access/control register, addressing-mode and BCD conversion semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

;;; ---- Supervisor Call, Program Mask and Addressing Mode ---------------------

(defs390 svc (:since :s360) (:doc "Supervisor Call")
  (setf (s390-svc-code cpu) i2)
  (raise :syscall))

(defs390 spm (:since :s360) (:doc "Set Program Mask")
  (let ((v (g32 r1)))
    (set-cc (bit-field v 28 2))
    (setf (s390-pm cpu) (bit-field v 24 4))))

(defs390 ipm (:since :s370xa) (:doc "Insert Program Mask")
  (let ((v (logior (ash (s390-cc cpu) 28) (ash (s390-pm cpu) 24))))
    (set-g32 r1 (logior (logand (g32 r1) #x00FFFFFF) v))))

;; the unupdated instruction address must be one of the new mode ([ZPOP] 7-436)
(defmacro def-sam (name bits)
  `(defs390 ,name (:since :zarch) (:doc ,(format nil "Set Addressing Mode (~D)" bits))
     ,@(when (< bits 64) `((unless (= (ash (insn-pc) ,(- bits)) 0) (raise :specification))))
     (setf (s390-amode cpu) ,bits)))
(def-sam sam24 24)
(def-sam sam31 31)
(def-sam sam64 64)
(defs390 tam (:since :zarch) (:doc "Test Addressing Mode")
  (let ((am (s390-amode cpu)))
    (set-cc (cond ((= am 24) 0) ((= am 31) 1) (t 3)))))

;;; ---- Access Registers (ESA/390+) and Control Registers (S/370+) ------------

(defs390 ear (:since :esa390) (:doc "Extract Access") (set-g32 r1 (reg ar r2)))
(defs390 sar (:since :esa390) (:doc "Set Access")     (set-reg ar r1 (g32 r2)))

(defs390 lam (:since :esa390) (:doc "Load Access Multiple")
  (align-or-spec (ea-bd b1 d1) 3)
  (probe-fetch (ea-bd b1 d1) (* 4 (+ (logand (- r2 r1) 15) 1)))
  (let ((addr (ea-bd b1 d1)) (r r1))
    (loop
      (set-reg ar r (mem 32 addr))
      (setq addr (s390-mask-addr cpu (wrap 64 (+ addr 4))))
      (when (= r r2) (return))
      (setq r (logand (+ r 1) 15)))))

(defs390 stam (:since :esa390) (:doc "Store Access Multiple")
  (align-or-spec (ea-bd b1 d1) 3)
  (probe-store (ea-bd b1 d1) (* 4 (+ (logand (- r2 r1) 15) 1)))
  (let ((addr (ea-bd b1 d1)) (r r1))
    (loop
      (set-mem 32 addr (reg ar r))
      (setq addr (s390-mask-addr cpu (wrap 64 (+ addr 4))))
      (when (= r r2) (return))
      (setq r (logand (+ r 1) 15)))))

(defmacro no-implicit-trace (r v on)
  "the bits ON of control register 12 turn on implicit tracing, whose entries BALR, PC and others would make: refused by name"
  `(when (and (= ,r 12) (/= (logand ,v ,on) 0)) (refuse +refused-implicit-trace+)))

(defs390 lctl (:since :s370) (:doc "Load Control (32)")
  (privileged)
  (align-or-spec (ea-bd b1 d1) 3)
  (probe-fetch (ea-bd b1 d1) (* 4 (+ (logand (- r2 r1) 15) 1)))
  (let ((addr (ea-bd b1 d1)) (r r1))
    (loop
      (let ((hi (logand (reg cr r) #xFFFFFFFF00000000)))
        (let ((v (mem 32 addr)))
          ;; bit 32 is branch tracing's in the 31-bit levels, a bit of the address in z/Architecture; bit 62 ASN tracing's
          (feature-case (:g64 (no-implicit-trace r v 2)) (:s370xa (no-implicit-trace r v #x80000002)) (t nil))
          (set-reg cr r (logior hi v))))
      (setq addr (s390-mask-addr cpu (wrap 64 (+ addr 4))))
      (when (= r r2) (return))
      (setq r (logand (+ r 1) 15)))))

(defs390 stctl (:since :s370) (:doc "Store Control (32)")
  (privileged)
  (align-or-spec (ea-bd b1 d1) 3)
  (probe-store (ea-bd b1 d1) (* 4 (+ (logand (- r2 r1) 15) 1)))
  (let ((addr (ea-bd b1 d1)) (r r1))
    (loop
      (set-mem 32 addr (wrap 32 (reg cr r)))
      (setq addr (s390-mask-addr cpu (wrap 64 (+ addr 4))))
      (when (= r r2) (return))
      (setq r (logand (+ r 1) 15)))))

(defs390 lctlg (:since :zarch) (:doc "Load Control (64)")
  (privileged)
  (align-or-spec (ea-by b1 dl dh) 7)
  (probe-fetch (ea-by b1 dl dh) (* 8 (+ (logand (- r2 r1) 15) 1)))
  (let ((addr (ea-by b1 dl dh)) (r r1))
    (loop
      (let ((v (mem 64 addr)))
        (no-implicit-trace r v #xC000000000000002)
        (set-reg cr r v))
      (setq addr (s390-mask-addr cpu (wrap 64 (+ addr 8))))
      (when (= r r2) (return))
      (setq r (logand (+ r 1) 15)))))

(defs390 stctg (:since :zarch) (:doc "Store Control (64)")
  (privileged)
  (align-or-spec (ea-by b1 dl dh) 7)
  (probe-store (ea-by b1 dl dh) (* 8 (+ (logand (- r2 r1) 15) 1)))
  (let ((addr (ea-by b1 dl dh)) (r r1))
    (loop
      (set-mem 64 addr (reg cr r))
      (setq addr (s390-mask-addr cpu (wrap 64 (+ addr 8))))
      (when (= r r2) (return))
      (setq r (logand (+ r 1) 15)))))

;;; ---- Convert to Binary / Convert to Decimal (Packed BCD <-> Binary) --------

(defun s390-cvb-packed (val)
  "Decode 64-bit packed BCD VAL (15 digits + sign nibble) -> (values signed-int valid-p)."
  (declare (type (unsigned-byte 64) val))
  (let ((acc 0) (ok 1) (sign (logand val #xF)))
    (declare (type (signed-byte 64) acc) (type (unsigned-byte 8) ok sign))
    (when (< sign 10) (setq ok 0))
    (loop for k from 15 downto 1 do
      (let ((d (bit-field val (* k 4) 4)))
        (if (>= d 10) (setq ok 0) (setq acc (+ (* acc 10) d)))))
    (when (or (= sign #xB) (= sign #xD)) (setq acc (- acc)))
    (values acc ok)))

(defun s390-cvd-packed (sval)
  "Encode signed 64-bit SVAL into 64-bit packed BCD (15 digits + sign C/D)."
  (declare (type (signed-byte 64) sval))
  (let* ((neg (< sval 0))
         (mag (if neg (- sval) sval))
         (res (if neg #xD #xC)))
    (declare (type (unsigned-byte 64) mag res))
    (loop for k from 1 to 15 do
      (let ((d (rem mag 10)))
        (setq mag (truncate mag 10))
        (setq res (logior res (ash d (* k 4))))))
    res))

(defs390 cvb (:since :s360) (:doc "Convert to Binary (64-bit BCD -> 32s)")
  (multiple-value-bind (v ok) (s390-cvb-packed (mem 64 (ea-xbd x2 b1 d1)))
    (when (= ok 0) (raise :data))
    ;; a number of more than 32 bits: its rightmost 32 are placed, then the exception ([ZPOP] 7-266)
    (set-g32 r1 (wrap 32 v))
    (when (or (< v -2147483648) (> v 2147483647)) (raise :divide-error))))

(defs390 cvby (:since :zarch) (:doc "Convert to Binary (long disp)")
  (multiple-value-bind (v ok) (s390-cvb-packed (mem 64 (ea-xby x2 b1 dl dh)))
    (when (= ok 0) (raise :data))
    ;; a number of more than 32 bits: its rightmost 32 are placed, then the exception ([ZPOP] 7-266)
    (set-g32 r1 (wrap 32 v))
    (when (or (< v -2147483648) (> v 2147483647)) (raise :divide-error))))

(defs390 cvd (:since :s360) (:doc "Convert to Decimal (32s -> 64-bit BCD)")
  (set-mem 64 (ea-xbd x2 b1 d1) (s390-cvd-packed (g32s r1))))

(defs390 cvdy (:since :zarch) (:doc "Convert to Decimal (long disp)")
  (set-mem 64 (ea-xby x2 b1 dl dh) (s390-cvd-packed (g32s r1))))
