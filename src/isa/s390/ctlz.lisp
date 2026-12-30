;;;; ctlz.lisp - the control instructions of S/370-XA, ESA/390 and z/Architecture: PSW, keys, tables, prefix, signals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 10 and, for the 31-bit levels, [ESAPOP] chapter 10. The forms that are the same as the S/370's are
;;;; in ctl370.lisp; storage and its keys are zdat.lisp's. The model is one CPU without a TLB, so an instruction that
;;;; clears TLB or ALB entries has only its effect on storage and registers.
;;;;
;;;; What depends on the machine is a NOTINLINE function here that a machine defines again: S390-SYSIB, the
;;;; system-information blocks of STORE SYSTEM INFORMATION. Without one, no block is available (condition code 3).
;;;; Where the manual leaves a choice: a conditional SET STORAGE KEY EXTENDED that changes a key sets all of it
;;;; (condition code 1); IDTE's condition code stays unchanged.

(in-package :isa.s390)

(declaim (notinline s390-sysib))
(defun s390-sysib (cpu fc s1 s2 a)
  "store system-information block FC.S1.S2 at the logical address A -> 1, or 0 when it is not available"
  (declare (type s390 cpu) (type (unsigned-byte 8) fc) (type (unsigned-byte 16) s1 s2) (type (unsigned-byte 64) a)
           (ignore cpu fc s1 s2 a))
  0)

;;; ---- the PSW ------------------------------------------------------------------------------------------

(defun z-psw-image (cpu)
  "bits 0-63 of z/Architecture's current PSW ([ZPOP] 4-5): the condition code, the program mask and the addressing mode
   put in"
  (declare (type s390 cpu))
  (let ((am (s390-amode cpu)))
    (the (unsigned-byte 64)
         (logior (logand (s390-psw-hi cpu) #xFFFFC0FE00000000) (ash (s390-cc cpu) 44) (ash (s390-pm cpu) 40)
                 (if (= am 64) #x180000000 (if (= am 31) #x80000000 0))))))

(defun x-psw-image (cpu)
  "the current PSW of S/370-XA or ESA/390 with the instruction address IA ([ESAPOP] 4-5)"
  (declare (type s390 cpu))
  (the (unsigned-byte 64)
       (logior (logand (s390-psw-hi cpu) #xFFFFC00000000000) (ash (s390-cc cpu) 44) (ash (s390-pm cpu) 40)
               (if (= (s390-amode cpu) 31) #x80000000 0) (logand (s390-pc cpu) #x7FFFFFFF))))

(defun z-psw-invalid (hi ia)
  "1 when z/Architecture's PSW (HI, IA) makes an early specification exception ([ZPOP] 6-9)"
  (declare (type (unsigned-byte 64) hi ia))
  (let ((mode (bit-field hi 31 2)))
    (b2i (or (/= (logand hi #xB80800FE7FFFFFFF) 0) (= mode 2)
             (and (= mode 0) (/= (ash ia -24) 0)) (and (= mode 1) (/= (ash ia -31) 0))))))

(defun z-set-psw (cpu hi ia)
  "make (HI, IA) the current PSW -> 1 when it is not valid"
  (declare (type s390 cpu) (type (unsigned-byte 64) hi ia))
  (let ((mode (bit-field hi 31 2)))
    (setf (s390-psw-hi cpu) hi (s390-cc cpu) (bit-field hi 44 2) (s390-pm cpu) (bit-field hi 40 4)
          (s390-amode cpu) (if (= mode 3) 64 (if (= mode 1) 31 24)) (s390-pc cpu) ia (s390-npc cpu) ia)
    (the (unsigned-byte 1) (z-psw-invalid hi ia))))

(defun x-set-psw (cpu v)
  "make V the current PSW of S/370-XA or ESA/390 -> 1 when it is not valid ([ESAPOP] 6-9)"
  (declare (type s390 cpu) (type (unsigned-byte 64) v))
  (let ((ia (logand v #x7FFFFFFF)) (a (bit-at v 31)))
    (declare (type (unsigned-byte 64) ia))
    (setf (s390-psw-hi cpu) v (s390-cc cpu) (bit-field v 44 2) (s390-pm cpu) (bit-field v 40 4)
          (s390-amode cpu) (if (= a 1) 31 24) (s390-pc cpu) ia (s390-npc cpu) ia)
    (the (unsigned-byte 1)
         (b2i (or (/= (logand v #xB80000FF00000000) 0) (= (bit-at v 51) 0) (and (= a 0) (/= (ash ia -24) 0)))))))

;; the new PSW is current when it is found invalid: the exception is the next instruction's, with an instruction-length
;; code of 0
(defmacro psw-loaded (invalid)
  `(when (= ,invalid 1) (setf (s390-ilc cpu) 0) (raise :specification)))

(defs390 lpsw (:since :s370xa) (:doc "Load PSW")
  (privileged)
  (let ((a (ea-bd b1 d1)))
    (align-or-spec a 7)
    (let ((v (mem 64 a)))
      (feature-case
        ;; the short PSW: bit 12 is one there, and inverted
        (:g64 (when (= (bit-at v 51) 0) (raise :specification))
              (psw-loaded (z-set-psw cpu (logxor (logand v #xFFFFFFFF80000000) (ash 1 51)) (logand v #x7FFFFFFF))))
        (t (psw-loaded (x-set-psw cpu v)))))))

(defmacro load-psw-extended (addr)
  `(progn (privileged)
          (let ((a ,addr))
            (align-or-spec a 7)
            (let* ((hi (mem 64 a)) (ia (mem 64 (ea+ a 8)))) (psw-loaded (z-set-psw cpu hi ia))))))
(defs390 lpswe (:since :zarch) (:doc "Load PSW Extended") (load-psw-extended (ea-bd b1 d1)))
;; it differs from LPSWE in the breaking-event address only
(defs390 lpswey (:since :zarch) (:doc "Load PSW Extended (long displacement)") (load-psw-extended (ea-by b1 dl dh)))

(defs390 epsw (:since :zarch) (:doc "Extract PSW")
  (let ((p (z-psw-image cpu)))
    (set-g32 r1 (ash p -32))
    (when (/= r2 0) (set-g32 r2 (wrap 32 p)))))

;; the new system mask is in the PSW when it is found invalid
(defmacro set-system-mask (m)
  `(let ((sm ,m))
     (setf (s390-psw-hi cpu) (logior (logand (s390-psw-hi cpu) #x00FFFFFFFFFFFFFF) (ash sm 56)))
     (when (/= (logand sm #xB8) 0) (raise :specification))))
(defmacro system-mask () '(bit-field (s390-psw-hi cpu) 56 8))
(defs390 ssm (:since :s370xa) (:doc "Set System Mask")
  (privileged)
  (when (= (cr32-bit 0 1) 1) (raise :special-operation))
  (set-system-mask (mem 8 (ea-bd b1 d1))))
(defs390 stnsm (:since :s370xa) (:doc "Store Then AND System Mask")
  (privileged)
  (let ((m (system-mask))) (set-mem 8 (ea-bd b1 d1) m) (set-system-mask (logand m i2))))
(defs390 stosm (:since :s370xa) (:doc "Store Then OR System Mask")
  (privileged)
  (let ((m (system-mask))) (set-mem 8 (ea-bd b1 d1) m) (set-system-mask (logior m i2))))

;;; ---- storage keys of 4K-byte blocks ------------------------------------------------------------------

(defmacro block-of (r) "the address of the 4K-byte block in general register R"
  `(logand (s390-mask-addr cpu (g64 ,r)) #xFFFFFFFFFFFFF000))
(defmacro installed (aa) "the absolute address AA, after its addressing check"
  `(let ((iaa ,aa)) (unless (z-installed-p cpu iaa) (raise :address-error)) iaa))

(defun key-conditional (old new mr mc)
  "1 when the key OLD must be set to NEW: the reference bit (MR 1) or the change bit (MC 1) alone is no reason"
  (declare (type (unsigned-byte 8) old new) (type (unsigned-byte 1) mr mc))
  (let ((d (logxor old new)))
    (the (unsigned-byte 1)
         (b2i (or (/= (logand d #xF8) 0) (and (= mr 0) (/= (logand d +key-r+) 0)) (and (= mc 0) (/= (logand d +key-c+) 0)))))))

;; general register R as the address of the next block: as a 64-bit address, or the word with zeros on its left
(defmacro set-block (r a)
  `(let ((na ,a))
     (declare (type (unsigned-byte 64) na))
     (if (= (s390-amode cpu) 64)
         (set-g64 ,r (logior (logand na #xFFFFFFFFFFFFF000) (logand (g64 ,r) 4095)))
         (set-g32 ,r (logior (logand (s390-mask-addr cpu na) #xFFFFF000) (logand (g64 ,r) 4095))))))

(defs390 sske (:since :s370xa) (:doc "Set Storage Key Extended")
  (privileged)
  (let ((new (logand (g64 r1) #xFE)) (a (block-of r2)))
    (declare (type (unsigned-byte 8) new))
    (feature-case
      (:g64
       (let* ((mr (bit-at m3 2)) (mc (bit-at m3 1)) (cond-p (= (logior mr mc) 1)))
         (if (= (bit-at m3 0) 0)
             (let* ((aa (installed (z-absolute cpu a 1))) (old (z-key aa)))
               (when (or (not cond-p) (= (key-conditional old new mr mc) 1)) (z-set-key aa new))
               (when cond-p
                 (set-cc (key-conditional old new mr mc))
                 (set-g64 r1 (logior (logand (g64 r1) #xFFFFFFFFFFFF00FF) (ash old 8)))))
             ;; the blocks up to the next 1M boundary, at absolute addresses
             (loop
               (let* ((aa (installed a)) (old (z-key aa)))
                 (when (or (not cond-p) (= (key-conditional old new mr mc) 1)) (z-set-key aa new)))
               (setq a (wrap 64 (+ a 4096)))
               (set-block r2 a)
               (when (= (logand a #xFFFFF) 0) (when cond-p (set-cc 3)) (return))))))
      (t (z-set-key (installed (z-absolute cpu a 0)) new)))))

(defs390 iske (:since :s370xa) (:doc "Insert Storage Key Extended")
  (privileged)
  (let ((k (z-key (installed (z-absolute cpu (block-of r2) (z-mode))))))
    (set-g64 r1 (logior (logand (g64 r1) #xFFFFFFFFFFFFFF00) k))))

(defs390 rrbe (:since :s370xa) (:doc "Reset Reference Bit Extended: CC = R, C before")
  (privileged)
  (let* ((aa (installed (z-absolute cpu (block-of r2) (z-mode)))) (k (z-key aa)))
    (set-cc (bit-field k 1 2))
    (z-set-key aa (logand k (lognot +key-r+)))))

(defmacro def-reference-bits (name doc reset)
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (privileged)
     (let ((a (logand (block-of r2) #xFFFFFFFFFFFC0000)) (v 0))
       (declare (type (unsigned-byte 64) a v))
       (installed (+ a #x3F000))
       (dotimes (i 64)
         (let ((k (z-key (+ a (* i 4096)))))
           (declare (type (unsigned-byte 8) k))
           (setq v (logior (wrap 64 (ash v 1)) (bit-at k 2)))
           ,@(when reset '((z-set-key (+ a (* i 4096)) (logand k (lognot +key-r+)))))))
       (set-g64 r1 v))))
(def-reference-bits rrbm "Reset Reference Bits Multiple" t)
(def-reference-bits irbm "Insert Reference Bits Multiple" nil)

(defmacro extraction-authority () "in the problem state it needs CR0 bit 36 ([ZPOP] 5-45)"
  '(when (and (= (psw-bit 15) 1) (= (cr32-bit 0 4) 0)) (raise :privileged)))
(defmacro dat-on () '(when (= (psw-bit 5) 0) (raise :special-operation)))

(defs390 ivsk (:since :s370xa) (:doc "Insert Virtual Storage Key")
  (dat-on)
  (extraction-authority)
  (let* ((va (s390-mask-addr cpu (g64 r2))) (asce (z-current-asce (z-space cpu) r2 0 va)))
    (multiple-value-bind (code ra fl) (z-walk cpu asce va (z-mode))
      (declare (type (unsigned-byte 64) code ra fl))
      (when (/= code 0)
        (setf (s390-teid cpu) (logior (logand va #xFFFFFFFFFFFFF000) #x800 (z-space cpu)))
        (x-raise (wrap 16 code)))
      (let ((aa (installed (if (/= (logand fl +wk-absolute+) 0) ra (z-absolute cpu ra (z-mode))))))
        (set-g64 r1 (logior (logand (g64 r1) #xFFFFFFFFFFFFFF00) (logand (z-key aa) #xF8)))))))

(defun z-clear-block (cpu aa)
  "zeros into the 4K-byte block at absolute AA"
  (declare (type s390 cpu) (type (unsigned-byte 64) aa))
  (dotimes (i 512) (z-abs-write cpu (+ aa (* 8 i)) 64 0))
  nil)

;; low-address protection of a store of a whole block at address A
(defmacro block-low-protection (a)
  `(when (and (= (cr32-bit 0 3) 1) (or (= ,a 0) (and (= (z-mode) 1) (= ,a 4096))))
     (setf (s390-teid cpu) (logior ,a #x480))
     (raise :protection)))

(defs390 tb (:since :s370xa) (:doc "Test Block: every block of the main storage is usable")
  (privileged)
  (let* ((a (block-of r2)) (aa (installed (z-absolute cpu a (z-mode)))))
    (block-low-protection a)
    (z-clear-block cpu aa)
    (if (= (s390-amode cpu) 64) (set-g64 0 0) (set-g32 0 0))
    (set-cc 0)))

(defs390 pfmf (:since :zarch) (:doc "Perform Frame Management Function")
  (privileged)
  (let* ((v (g64 r1)) (size (bit-field v 12 3)) (sk (bit-at v 17)) (cf (bit-at v 16)) (new (logand v #xFE))
         (mr (bit-at v 10)) (mc (bit-at v 9)) (a (block-of r2)) (cond-p (= (logior mr mc) 1)))
    (declare (type (unsigned-byte 8) new))
    (when (or (/= (logand v #xFFFC0101) 0) (> size 2) (and (= size 2) (= (s390-amode cpu) 24))) (raise :specification))
    ;; to the next 1M boundary at most: a 2G frame goes on when the instruction is run again (it is interruptible)
    (loop
      (let ((aa (installed (if (= size 0) (z-absolute cpu a 1) a))))
        (when (= cf 1) (block-low-protection a) (z-clear-block cpu aa))
        (when (and (= sk 1) (or (not cond-p) (= (key-conditional (z-key aa) new mr mc) 1))) (z-set-key aa new)))
      (when (= size 0) (return))
      (setq a (wrap 64 (+ a 4096)))
      (set-block r2 a)
      (when (= (logand a #xFFFFF) 0)
        (when (and (= size 2) (/= (logand a #x7FFFFFFF) 0)) (branch-to (insn-pc)))
        (return)))))

;;; ---- real storage --------------------------------------------------------------------------------------

(defmacro real-address (r mask) `(let ((ra (s390-mask-addr cpu (g64 ,r)))) (align-or-spec ra ,mask) ra))
(defmacro def-real-storage (load store n since get set)
  `(progn
     (defs390 ,load (:since ,since) (:doc ,(format nil "Load Using Real Address (~D)" n))
       (privileged)
       (let* ((ra (real-address r2 ,(- (/ n 8) 1))) (v (z-vread cpu +sp-real+ 0 ra ,n (z-psw-key) (z-mode))))
         (x-exit) (,set r1 v)))
     (defs390 ,store (:since ,since) (:doc ,(format nil "Store Using Real Address (~D)" n))
       (privileged)
       (let ((ra (real-address r2 ,(- (/ n 8) 1))))
         (z-vwrite cpu +sp-real+ 0 ra ,n (,get r1) (z-psw-key) (z-mode)) (x-exit)))))
(def-real-storage lura stura 32 :esa390 g32 set-g32)
(def-real-storage lurag sturg 64 :zarch g64 set-g64)

;;; ---- the DAT tables' entries -------------------------------------------------------------------------

;; the doubleword or word table entry at real address EA, fetched and stored under the PSW key and low-address protection
(defmacro update-entry (n ea form)
  "store FORM, of the old entry E, at EA"
  `(let* ((ea ,ea) (aa (z-access cpu +sp-real+ 0 ea +acc-store+ (z-psw-key) (z-mode))))
     (declare (type (unsigned-byte 64) ea aa))
     (x-exit)
     (let ((e (z-abs-read cpu aa ,n))) (declare (type (unsigned-byte 64) e)) (z-abs-write cpu aa ,n ,form))))

(defs390 ipte (:since :s370xa) (:doc "Invalidate Page Table Entry")
  (privileged)
  (feature-case
    (:g64
     (let ((pto (logand (g64 r1) #xFFFFFFFFFFFFF800)) (px (bit-field (g64 r2) 12 8))
           (more (if (= r3 0) 0 (logand (g64 r3) 255))))
       (declare (type (unsigned-byte 16) px more))
       (when (> (+ px more) 255) (raise :specification))
       (dotimes (i (+ more 1))
         (update-entry 64 (wrap 64 (+ pto (* 8 (+ px i)))) (logior e #x400)))))
    (t (update-entry 32 (logand (+ (logand (g64 r1) #x7FFFFFC0) (* 4 (bit-field (g64 r2) 12 8))) #x7FFFFFFF)
                     (logior e #x400)))))

(defs390 rdp (:since :zarch) (:doc "Reset DAT Protection")
  (privileged)
  (update-entry 64 (wrap 64 (+ (logand (g64 r1) #xFFFFFFFFFFFFF800) (* 8 (bit-field (g64 r2) 12 8))))
                (logand e #xFFFFFFFFFFFFFDFF)))

(defs390 idte (:since :zarch) (:doc "Invalidate DAT Table Entry")
  (privileged)
  (let* ((v (g64 r2)) (dt (bit-field (g64 r1) 2 2)) (origin (logand (g64 r1) #xFFFFFFFFFFFFF000))
         (ix (logand (ash v (- (+ 20 (* 11 dt)))) 2047)))
    (declare (type (unsigned-byte 16) ix))
    (when (/= (logand v #xFC000) 0) (raise :specification))
    (when (= (bit-at v 11) 0)
      (dotimes (i (+ (logand v 2047) 1))
        (update-entry 64 (wrap 64 (+ origin (* 8 (logand (+ ix i) 2047)))) (logior e #x20))))))

(defs390 crdte (:since :zarch) (:doc "Compare and Replace DAT Table Entry")
  (privileged)
  (even-pairs)
  (let* ((dtt (bit-field (g64 r2) 2 3)) (v (g64 (odd r2))) (level (logand dtt 3)))
    (when (and (/= dtt 0) (< dtt 4)) (raise :specification))
    (when (/= (logand v #x3FF) 0) (raise :specification))
    (let* ((ea (if (= dtt 0)
                   (wrap 64 (+ (logand (g64 r2) #xFFFFFFFFFFFFF800) (* 8 (bit-field v 12 8))))
                   (wrap 64 (+ (logand (g64 r2) #xFFFFFFFFFFFFF000)
                               (* 8 (logand (ash v (- (+ 20 (* 11 level)))) 2047))))))
           (aa (z-access cpu +sp-real+ 0 ea +acc-store+ (z-psw-key) 1)))
      (declare (type (unsigned-byte 64) ea aa))
      (x-exit)
      (let ((old (z-abs-read cpu aa 64)))
        (if (= old (g64 r1))
            (progn (z-abs-write cpu aa 64 (g64 (odd r1))) (set-cc 0))
            (progn (set-g64 r1 old) (set-cc 1)))))))

(defmacro compare-swap-purge (n get set)
  `(progn (privileged)
          (check-even-reg r1)
          (let* ((a (logand (s390-mask-addr cpu (g64 r2)) (- #xFFFFFFFFFFFFFFFF ,(- (/ n 8) 1))))
                 (old (z-vread cpu +sp-real+ 0 a ,n (z-psw-key) (z-mode))))
            (x-exit)
            (if (= old (,get r1))
                (progn (z-vwrite cpu +sp-real+ 0 a ,n (,get (odd r1)) (z-psw-key) (z-mode))
                       (x-exit)
                       (set-cc 0))
                (progn (,set r1 old) (set-cc 1))))))
(defs390 csp (:since :esa390) (:doc "Compare and Swap and Purge") (compare-swap-purge 32 g32 set-g32))
(defs390 cspg (:since :zarch) (:doc "Compare and Swap and Purge (64)") (compare-swap-purge 64 g64 set-g64))
(defs390 palb (:since :esa390) (:doc "Purge ALB: there is no ALB") (privileged))

;;; ---- translated addresses ---------------------------------------------------------------------------

(defmacro art-code-p (c) "true for the exceptions of access-register translation that complete an instruction"
  `(and (>= ,c +exc-alet-spec+) (<= ,c +exc-ext-auth+)))

;; the ASCE for LRA and STRAG: of the PSW's address-space control, even with DAT off
(defmacro control-asce (ar va)
  `(z-asce cpu (bit-field (s390-psw-hi cpu) 46 2) ,ar 0 ,va (z-mode)))

(defmacro load-real-address (ea long)
  "LONG: a 64-bit result in every addressing mode"
  `(progn
     (privileged)
     (let* ((va ,ea) (asce (control-asce b1 va)) (ac (s390-exc cpu)) (wide ,(if long t '(= (s390-amode cpu) 64))))
       (declare (type (unsigned-byte 16) ac))
       (if (/= ac 0)
           (progn (unless (art-code-p ac) (return-from s390-sem 0))
                  (setf (s390-exc cpu) 0)
                  (set-g32 r1 (logior #x80000000 ac)) (set-cc 3))
           (multiple-value-bind (code a fl) (z-walk cpu asce va (z-mode))
             (declare (type (unsigned-byte 64) code a fl))
             (when (or (= code +exc-addressing+) (= code +exc-xlate-spec+)) (x-raise (wrap 16 code)))
             (let ((low (= (ash a -31) 0)))
               (cond ((and (= code 0) (not low) (not wide)) (raise :special-operation))
                     ((or (>= code +exc-asce-type+)
                          (and (/= code 0) (not low)
                               (or (not wide) (and (= code +exc-segment+) (/= (logand fl +wk-outside+) 0)))))
                      (set-g32 r1 (logior #x80000000 code)) (set-cc 3))
                     (t (if (and wide (or (= code 0) (= (logand fl +wk-outside+) 0))) (set-g64 r1 a) (set-g32 r1 (wrap 32 a)))
                        (set-cc (cond ((= code 0) 0)
                                      ((/= (logand fl +wk-outside+) 0) 3)
                                      ((= code +exc-segment+) 1)
                                      (t 2)))))))))))
(defs390 lra (:since :s370xa) (:doc "Load Real Address") (load-real-address (ea-xbd x2 b1 d1) nil))
(defs390 lray (:since :zarch) (:doc "Load Real Address (long displacement)") (load-real-address (ea-xby x2 b1 dl dh) nil))
(defs390 lrag (:since :zarch) (:doc "Load Real Address (64)") (load-real-address (ea-xby x2 b1 dl dh) t))

(defs390 strag (:since :zarch) (:doc "Store Real Address")
  (privileged)
  (let ((to (ea-bd b1 d1)) (va (ea-bd b2 d2)))
    (align-or-spec to 7)
    (let ((asce (control-asce b2 va)))
      (x-exit)
      (multiple-value-bind (code a fl) (z-walk cpu asce va 1)
        (declare (type (unsigned-byte 64) code a fl) (ignore fl))
        (when (/= code 0)
          (setf (s390-teid cpu) (logior (logand va #xFFFFFFFFFFFFF000) #x800 (bit-field (s390-psw-hi cpu) 46 2)))
          (x-raise (wrap 16 code)))
        (z-vwrite cpu +sp-real+ 0 to 64 a (z-psw-key) 1)
        (x-exit)))))

(defs390 lptea (:since :zarch) (:doc "Load Page Table Entry Address")
  (privileged)
  (when (> m4 4) (raise :specification))
  (let* ((va (s390-mask-addr cpu (g64 r2)))
         (asce (z-asce cpu (if (= m4 4) (bit-field (s390-psw-hi cpu) 46 2) (wrap 2 m4)) r2 0 va 1))
         (ac (s390-exc cpu)))
    (declare (type (unsigned-byte 16) ac))
    (if (/= ac 0)
        (progn (unless (art-code-p ac) (return-from s390-sem 0))
               (setf (s390-exc cpu) 0)
               (set-g64 r1 ac) (set-cc 3))
        (progn
          (when (= (bit-at asce 5) 1) (raise :special-operation))
          (multiple-value-bind (code a fl) (z-walk64 cpu asce va 1)
            (declare (type (unsigned-byte 64) code a fl))
            (when (or (= code +exc-addressing+) (= code +exc-xlate-spec+)) (x-raise (wrap 16 code)))
            (let ((p (logand fl 1)))
              (cond ((and (= code 0) (= (logand fl +wk-large+) 0)) (set-g64 r1 a) (set-cc p))
                    ((or (= code 0) (= (logand fl +wk-outside+) 0))
                     (set-g64 r1 (logior a (ash p 2) (if (= code 0) 0 (bit-field fl 4 2)))) (set-cc 2))
                    (t (set-g64 r1 code) (set-cc 3)))))))))

(defs390 tprot (:since :s370xa) (:doc "Test Protection")
  (privileged)
  (let* ((a (ea-bd b1 d1)) (key (bit-field (ea-bd b2 d2) 4 4)) (sp (z-space cpu)) (z (z-mode))
         (asce (z-asce cpu sp b1 0 a z)) (ac (s390-exc cpu)) (store-ok 1))
    (declare (type (unsigned-byte 16) ac) (type (unsigned-byte 1) store-ok) (type (unsigned-byte 64) asce))
    (when (/= ac 0)
      (unless (art-code-p ac) (return-from s390-sem 0))
      (setf (s390-exc cpu) 0) (set-cc 3) (return-from s390-sem 0))
    ;; a store that the access-list entry does not allow
    (when (= sp +sp-ar+)
      (z-asce cpu sp b1 1 a z)
      (when (/= (s390-exc cpu) 0) (setq store-ok 0) (setf (s390-exc cpu) 0)))
    (let ((fetch (z-access cpu sp asce a +acc-fetch+ key z)) (code (s390-exc cpu)))
      (declare (type (unsigned-byte 64) fetch) (type (unsigned-byte 16) code))
      (when (or (= code +exc-addressing+) (= code +exc-xlate-spec+)) (return-from s390-sem 0))
      (setf (s390-exc cpu) 0)
      (cond ((= code +exc-protection+) (set-cc 2))
            ((= fetch +z-no+) (set-cc 3))
            (t ;; the store test leaves the change bit as it was
             (let ((k (z-key fetch)))
               (z-access cpu sp asce a +acc-store+ key z)
               (z-set-key fetch k)
               (when (/= (s390-exc cpu) 0) (setq store-ok 0) (setf (s390-exc cpu) 0))
               (set-cc (- 1 store-ok))))))))

;;; ---- the prefix, the clocks and the CPU's identity ------------------------------------------------------

(defs390 spx (:since :s370xa) (:doc "Set Prefix")
  (privileged)
  (let ((a (ea-bd b1 d1)))
    (align-or-spec a 3)
    (let ((p (logand (mem 32 a) (feature-case (:g64 #x7FFFE000) (t #x7FFFF000)))))
      (installed p)
      (feature-case (:g64 (installed (+ p 4096))) (t nil))
      (setf (s390-px cpu) p))))
(defs390 stpx (:since :s370xa) (:doc "Store Prefix")
  (privileged)
  (let ((a (ea-bd b1 d1))) (align-or-spec a 3) (set-mem 32 a (s390-px cpu))))

(defs390 stckf (:since :zarch) (:doc "Store Clock Fast") (set-mem 64 (ea-bd b1 d1) (s390-tod cpu)) (set-cc 0))
;; the clock has 64 bits here; bits 64-103 are not zero in the manual's extended value, so that it is unique
(defs390 stcke (:since :esa390) (:doc "Store Clock Extended")
  (let ((a (ea-bd b1 d1)) (tod (s390-tod cpu)))
    (probe-store a 16)
    (set-mem 64 a (ash tod -8))
    (set-mem 64 (ea+ a 8) (logior (ash (logand tod 255) 56) #x10000 (logand (s390-todpr cpu) #xFFFF)))
    (set-cc 0)))
(defs390 sckpf (:since :esa390) (:doc "Set Clock Programmable Field")
  (privileged)
  (when (/= (bit-field (g64 0) 16 16) 0) (raise :specification))
  (setf (s390-todpr cpu) (logand (g64 0) #xFFFF)))

;; the offset of the TOD clock from the physical clock is the user's epoch difference alone: no steering episode is under
;; way, there is no synchronisation-check offset, and the multiple-epoch facility is not installed
(defs390 ptff (:since :zarch) (:doc "Perform Timing Facility Function: QAF, QTO, QSI, QPT, QTOU, STO and STOU")
  (let* ((fc (logand (g64 0) 255)) (pb (s390-mask-addr cpu (g64 1))) (d (s390-toded cpu))
         (phys (wrap 64 (- (s390-tod cpu) d))))
    (declare (type (unsigned-byte 64) d phys))
    (unless (or (<= fc 3) (= fc 5) (= fc 65) (= fc 69)) (raise :specification))
    (with-ar 1
      (cond ((= fc 0) (probe-store pb 16) (set-mem 64 pb #xF400000000000000) (set-mem 64 (ea+ pb 8) #x4400000000000000))
            ((= fc 3) (set-mem 64 pb phys))
            ((= fc 2) (probe-store pb 56) (set-mem 64 pb phys) (dotimes (i 6) (set-mem 64 (ea+ pb (* 8 (+ i 1))) 0)))
            ((< fc 64)
             (probe-store pb (if (= fc 1) 32 40))
             (set-mem 64 pb phys) (set-mem 64 (ea+ pb 8) 0) (set-mem 64 (ea+ pb 16) d) (set-mem 64 (ea+ pb 24) d)
             (when (= fc 5) (set-mem 64 (ea+ pb 32) d)))
            (t (privileged)
               (let ((new (mem 64 pb)))
                 (setf (s390-toded cpu) new (s390-tod cpu) (wrap 64 (+ phys new)))))))
    (set-cc 0)))

(defs390 stsi (:since :esa390) (:doc "Store System Information")
  (privileged)
  (let* ((r0 (g32 0)) (v1 (g32 1)) (fc (bit-field r0 28 4)) (a (ea-bd b1 d1)))
    ;; this configuration is level 1, the basic machine
    (cond ((and (> fc 1) (< fc 15)) (set-cc 3))
          ((or (/= (logand r0 #x0FFFFF00) 0) (/= (ash v1 -16) 0)) (raise :specification))
          ((= fc 0) (set-g32 0 (logior (logand r0 #x0FFFFFFF) #x10000000)) (set-cc 0))
          (t (let* ((s1 (logand r0 255)) (s2 v1)
                    (valid (if (= fc 1) (or (and (= s1 1) (= s2 1)) (and (= s1 2) (or (= s2 1) (= s2 2))))
                               (and (= s1 1) (>= s2 2) (<= s2 6)))))
               (if (not valid)
                   (set-cc 3)
                   (progn (align-or-spec a 4095)
                          (set-cc (- 1 (s390-sysib cpu fc s1 s2 a)))
                          (x-exit)
                          (when (= (s390-cc cpu) 1) (set-cc 3)))))))))

;; one CPU, always horizontally polarized: a request for that is rejected for being so, one for vertical polarization
;; with no reason given; no topology change is ever pending
(defs390 ptf (:since :zarch) (:doc "Perform Topology Function")
  (privileged)
  (let ((v (g64 r1)))
    (when (> v 2) (raise :specification))
    (cond ((= v 2) (set-cc 0))
          (t (set-g64 r1 (logior v (if (= v 0) #x100 0))) (set-cc 2)))))

;; there is no cache to describe, and the CPU's speed is not known: ones, as for data that the model does not provide
(defs390 ecag (:since :zarch) (:doc "Extract CPU Attribute")
  (set-g64 r1 (if (= (logand (ea-by b1 dl dh) #xFFFFF0) 0) 0 #xFFFFFFFFFFFFFFFF)))

(defs390 lpp (:since :zarch) (:doc "Load Program Parameter")
  (privileged)
  (let ((a (ea-bd b1 d1))) (align-or-spec a 7) (setf (s390-pgmpar cpu) (mem 64 a))))

(defs390 tpei (:since :zarch) (:doc "Test Pending External Interruption")
  (privileged)
  (let* ((p (s390-extpend cpu))
         (v (logand (g64 r2) (logior (if (/= (logand p +extpend-emergency+) 0) #x4000 0)
                                     (if (/= (logand p +extpend-call+) 0) #x2000 0)))))
    (set-g64 r1 v)
    (set-cc (b2i (/= v 0)))))

(defs390 sigp (:since :s370xa) (:doc "Signal Processor: this CPU to itself, the only one")
  (privileged)
  ;; [ZPOP] 4-86 to 4-100. Sense, external call, emergency signal and start as the S/370's (ctl370.lisp); stop; sense
  ;; running status. An order that a CPU in the operating state does not take has the status incorrect state (bit 54);
  ;; one that is not assigned has invalid order (bit 62)
  (let* ((order (logand (ea-bd b1 d1) #xFF)) (p (s390-extpend cpu)) (status 0))
    (declare (type (unsigned-byte 8) order p) (type (unsigned-byte 32) status))
    (cond ((= order #x12)
           ;; set architecture: this level has one architectural mode, so the parameter asks for it or is not valid
           (setq status #x100))
          ((/= (logand (g32 r2) #xFFFF) (s390-cpuad cpu)) (set-cc 3) (return-from s390-sem 0))
          ((or (= order 1) (= order 2)) (when (/= (logand p +extpend-call+) 0) (setq status #x80)))
          ((or (= order 3) (= order 4) (= order 5)) nil)
          ((or (= order #x0D) (= order #x0E)) (setq status #x200))
          ((and (= order #x15) (= (z-mode) 1)) nil)
          ;; restart, the resets and store status act on a CPU that a machine must hold: not described
          ((or (= order 6) (= order 9) (= order #x0B) (= order #x0C) (= order #x13) (= order #x16) (= order #x17))
           (refuse +refused-undescribed+))
          (t (setq status 2)))
    (cond ((/= status 0) (set-g32 r1 status) (set-cc 1))
          (t (cond ((= order 2) (setf (s390-extpend cpu) (logior p +extpend-call+)))
                   ((= order 3) (setf (s390-extpend cpu) (logior p +extpend-emergency+)))
                   ((= order 5) (setf (s390-stop cpu) +stop-sigp+)))
             (set-cc 0)))))

;;; ---- MONITOR CALL ---------------------------------------------------------------------------------------------

(defs390 mc (:since :s370xa) (:doc "Monitor Call")
  (unless (= (logand i2 #xF0) 0) (raise :specification))
  (let ((class (logand i2 15)) (code (ea-bd b1 d1)))
    (when (= (bit-at (aref (s390-cr cpu) 8) (- 15 class)) 1)
      (z-real-write cpu 148 16 class (z-mode))
      (feature-case (:g64 (z-real-write cpu 176 64 code 1)) (t (z-real-write cpu 156 32 code 0)))
      (raise :monitor))))
