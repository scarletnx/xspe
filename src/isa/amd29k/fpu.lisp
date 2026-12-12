;;;; fpu.lisp - Am29000/Am29027 and Am29050 IEEE 754 floating-point instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Uses core's IEEE 754 primitives (src/core/float.lisp). Double-precision values
;;;; occupy register pairs (r, r+1) in big-endian word order (hi in r, lo in r+1).

(in-package :isa.amd29k)

(defun a29k-fpu-rm (cpu)
  "map FPE[2:1] rounding mode (0=RNE, 1=RUP, 2=RDN, 3=RTZ) to core RM (0,3,4,2)"
  (declare (type a29k-cpu cpu))
  (let ((rm (logand (ash (aref (a29k-sr cpu) +sr-fpe+) -1) 3)))
    (cond ((= rm 0) 0)
          ((= rm 1) 3)
          ((= rm 2) 4)
          (t        2))))

(defun a29k-cvt-rm (cpu rnd)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rnd))
  (cond ((= rnd 0) 0)
        ((= rnd 1) 3)
        ((= rnd 2) 4)
        ((= rnd 3) 2)
        (t (a29k-fpu-rm cpu))))

;;; ---- Single precision (32-bit) ----

(defa29k fadd ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (fadd :f32 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k fsub ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (fsub :f32 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k fmul ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (fmul :f32 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k fdiv ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (fdiv :f32 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k feq ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (a29k-bool (/= (feq :f32 a b) 0)) +sr-ipc+)))

(defa29k fgt ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (a29k-bool (/= (flt :f32 b a) 0)) +sr-ipc+)))

(defa29k fge ()
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (a29k-bool (/= (fle :f32 b a) 0)) +sr-ipc+)))

;;; ---- Double precision (64-bit register pairs) ----

(defa29k dadd ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-pair cpu rc (fadd :f64 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k dsub ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-pair cpu rc (fsub :f64 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k dmul ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-pair cpu rc (fmul :f64 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k ddiv ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-pair cpu rc (fdiv :f64 (a29k-fpu-rm cpu) a b) +sr-ipc+)))

(defa29k deq ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (a29k-bool (/= (feq :f64 a b) 0)) +sr-ipc+)))

(defa29k dgt ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (a29k-bool (/= (flt :f64 b a) 0)) +sr-ipc+)))

(defa29k dge ()
  (let ((a (a29k-read-pair cpu ra +sr-ipa+))
        (b (a29k-read-pair cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (a29k-bool (/= (fle :f64 b a) 0)) +sr-ipc+)))

;;; ---- Format conversions (CONVERT: fs/fd 0=int, 1=f32, 2=f64) ----

(defa29k convert ()
  (let ((rm (a29k-cvt-rm cpu rnd)))
    (cond
      ;; int -> f32
      ((and (= fs 0) (= fd 1))
       (let* ((u (a29k-read-reg cpu ra +sr-ipa+))
              (iv (if (/= ui 0) (the (signed-byte 64) u) (a29k-s32 u))))
         (a29k-write-reg cpu rc (int-to-f :f32 rm iv) +sr-ipc+)))
      ;; int -> f64
      ((and (= fs 0) (= fd 2))
       (let* ((u (a29k-read-reg cpu ra +sr-ipa+))
              (iv (if (/= ui 0) (the (signed-byte 64) u) (a29k-s32 u))))
         (a29k-write-pair cpu rc (int-to-f :f64 rm iv) +sr-ipc+)))
      ;; f32 -> int
      ((and (= fs 1) (= fd 0))
       (let* ((a (a29k-read-reg cpu ra +sr-ipa+))
              (iv (if (/= ui 0)
                      (fcvt-to-int :f32 rm a 0 #xFFFFFFFF)
                      (fcvt-to-int :f32 rm a -2147483648 2147483647))))
         (a29k-write-reg cpu rc (m32 iv) +sr-ipc+)))
      ;; f64 -> int
      ((and (= fs 2) (= fd 0))
       (let* ((a (a29k-read-pair cpu ra +sr-ipa+))
              (iv (if (/= ui 0)
                      (fcvt-to-int :f64 rm a 0 #xFFFFFFFF)
                      (fcvt-to-int :f64 rm a -2147483648 2147483647))))
         (a29k-write-reg cpu rc (m32 iv) +sr-ipc+)))
      ;; f32 -> f64
      ((and (= fs 1) (= fd 2))
       (let ((a (a29k-read-reg cpu ra +sr-ipa+)))
         (a29k-write-pair cpu rc (fcvt :f64 :f32 rm a) +sr-ipc+)))
      ;; f64 -> f32
      ((and (= fs 2) (= fd 1))
       (let ((a (a29k-read-pair cpu ra +sr-ipa+)))
         (a29k-write-reg cpu rc (fcvt :f32 :f64 rm a) +sr-ipc+)))
      ;; same format copy
      ((and (= fs 1) (= fd 1))
       (a29k-write-reg cpu rc (a29k-read-reg cpu ra +sr-ipa+) +sr-ipc+))
      ((and (= fs 2) (= fd 2))
       (a29k-write-pair cpu rc (a29k-read-pair cpu ra +sr-ipa+) +sr-ipc+))
      (t
       (a29k-write-reg cpu rc (a29k-read-reg cpu ra +sr-ipa+) +sr-ipc+)))))

;;; ---- Am29050 FPU extensions: SQRT, CLASS, FDMUL, FMAC/DMAC, FMSM/DMSM, MFACC/MTACC ----

(defa29k sqrt (:models (:am29050))
  (let ((rm (a29k-fpu-rm cpu)))
    (if (= fs 2)
        (let ((a (a29k-read-pair cpu ra +sr-ipa+)))
          (a29k-write-pair cpu rc (fsqrt :f64 rm a) +sr-ipc+))
        (let ((a (a29k-read-reg cpu ra +sr-ipa+)))
          (a29k-write-reg cpu rc (fsqrt :f32 rm a) +sr-ipc+)))))

(defa29k class (:models (:am29050))
  (let ((res 0))
    (declare (type (unsigned-byte 32) res))
    (if (= fs 2)
        (let ((a (a29k-read-pair cpu ra +sr-ipa+)))
          (setq res (logior (if (/= (fsign :f64 a) 0) #x80000000 0)
                            (cond ((fsnan-p :f64 a) #x20)
                                  ((fnan-p :f64 a)  #x10)
                                  ((finf-p :f64 a)  #x08)
                                  ((fsubnormal-p :f64 a) #x04)
                                  ((fzero-p :f64 a) #x01)
                                  (t #x02)))))
        (let ((a (a29k-read-reg cpu ra +sr-ipa+)))
          (setq res (logior (if (/= (fsign :f32 a) 0) #x80000000 0)
                            (cond ((fsnan-p :f32 a) #x20)
                                  ((fnan-p :f32 a)  #x10)
                                  ((finf-p :f32 a)  #x08)
                                  ((fsubnormal-p :f32 a) #x04)
                                  ((fzero-p :f32 a) #x01)
                                  (t #x02))))))
    (a29k-write-reg cpu rc res +sr-ipc+)))

(defa29k fdmul (:models (:am29050))
  (let* ((rm (a29k-fpu-rm cpu))
         (a (fcvt :f64 :f32 rm (a29k-read-reg cpu ra +sr-ipa+)))
         (b (fcvt :f64 :f32 rm (a29k-read-reg cpu rb +sr-ipb+))))
    (a29k-write-pair cpu rc (fmul :f64 rm a b) +sr-ipc+)))

(defa29k fmac (:models (:am29050))
  (let* ((rm (a29k-fpu-rm cpu))
         (a (a29k-read-reg cpu ra +sr-ipa+))
         (b (a29k-read-reg cpu rb +sr-ipb+))
         (prod (fmul :f32 rm a b))
         (idx (logand acn 3))
         (cur (the (unsigned-byte 32) (logand (aref (a29k-acc cpu) idx) #xFFFFFFFF)))
         (op (logand func 3))
         (res (cond ((= op 1) (fsub :f32 rm prod cur))
                    ((= op 2) (fsub :f32 rm cur prod))
                    ((= op 3) (fneg :f32 (fadd :f32 rm cur prod)))
                    (t        (fadd :f32 rm cur prod)))))
    (setf (aref (a29k-acc cpu) idx) (the (unsigned-byte 64) res))))

(defa29k dmac (:models (:am29050))
  (let* ((rm (a29k-fpu-rm cpu))
         (a (a29k-read-pair cpu ra +sr-ipa+))
         (b (a29k-read-pair cpu rb +sr-ipb+))
         (prod (fmul :f64 rm a b))
         (idx (logand acn 3))
         (cur (aref (a29k-acc cpu) idx))
         (op (logand func 3))
         (res (cond ((= op 1) (fsub :f64 rm prod cur))
                    ((= op 2) (fsub :f64 rm cur prod))
                    ((= op 3) (fneg :f64 (fadd :f64 rm cur prod)))
                    (t        (fadd :f64 rm cur prod)))))
    (setf (aref (a29k-acc cpu) idx) res)))

(defa29k fmsm (:models (:am29050))
  (let* ((rm (a29k-fpu-rm cpu))
         (a (a29k-read-reg cpu ra +sr-ipa+))
         (b (a29k-read-reg cpu rb +sr-ipb+))
         (cur (the (unsigned-byte 32) (logand (aref (a29k-acc cpu) 0) #xFFFFFFFF))))
    (a29k-write-reg cpu rc (fadd :f32 rm cur (fmul :f32 rm a b)) +sr-ipc+)))

(defa29k dmsm (:models (:am29050))
  (let* ((rm (a29k-fpu-rm cpu))
         (a (a29k-read-pair cpu ra +sr-ipa+))
         (b (a29k-read-pair cpu rb +sr-ipb+))
         (cur (aref (a29k-acc cpu) 0)))
    (a29k-write-pair cpu rc (fadd :f64 rm cur (fmul :f64 rm a b)) +sr-ipc+)))

(defa29k mfacc (:models (:am29050))
  (let ((val (aref (a29k-acc cpu) (logand fs 3))))
    (if (= fd 2)
        (a29k-write-pair cpu rc val +sr-ipc+)
        (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand val #xFFFFFFFF)) +sr-ipc+))))

(defa29k mtacc (:models (:am29050))
  (let ((idx (logand fs 3)))
    (if (= fd 2)
        (setf (aref (a29k-acc cpu) idx) (a29k-read-pair cpu ra +sr-ipa+))
        (setf (aref (a29k-acc cpu) idx) (the (unsigned-byte 64) (a29k-read-reg cpu ra +sr-ipa+))))))
