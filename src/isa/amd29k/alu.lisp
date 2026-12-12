;;;; alu.lisp - Am29000/Am29050 integer ALU, constants, comparisons, shifts, byte/hw and mul/div.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

;;; ---- Arithmetic helpers ----

(defun a29k-do-add (cpu rc a b cin trap-signed trap-unsigned)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rc cin trap-signed trap-unsigned)
           (type (unsigned-byte 32) a b))
  (let* ((sum (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b) cin))
         (res (the (unsigned-byte 32) (logand sum #xFFFFFFFF)))
         (carry (if (> sum #xFFFFFFFF) 1 0))
         (ovf (if (and (zerop (logand (logxor a b) #x80000000))
                       (not (zerop (logand (logxor a res) #x80000000))))
                  1 0)))
    (a29k-set-alu-flags cpu res carry ovf)
    (cond ((and (/= trap-signed 0) (/= ovf 0)) (a29k-raise-trap cpu +trap-out-of-range+))
          ((and (/= trap-unsigned 0) (/= carry 0)) (a29k-raise-trap cpu +trap-out-of-range+))
          (t (a29k-write-reg cpu rc res +sr-ipc+))))
  0)

(defun a29k-do-sub (cpu rc a b borrow-in trap-signed trap-unsigned)
  "compute A - B - (1 - C_in) in Am29000 carry convention: C=1 means NO borrow (A >= B)"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rc borrow-in trap-signed trap-unsigned)
           (type (unsigned-byte 32) a b))
  ;; Am29000 SUB computes A + ~B + 1; SUBC computes A + ~B + C
  (let* ((nb (m32 (lognot b)))
         (sum (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) nb) borrow-in))
         (res (the (unsigned-byte 32) (logand sum #xFFFFFFFF)))
         (carry (if (> sum #xFFFFFFFF) 1 0))
         (ovf (if (and (not (zerop (logand (logxor a b) #x80000000)))
                       (not (zerop (logand (logxor a res) #x80000000))))
                  1 0)))
    (a29k-set-alu-flags cpu res carry ovf)
    (cond ((and (/= trap-signed 0) (/= ovf 0)) (a29k-raise-trap cpu +trap-out-of-range+))
          ((and (/= trap-unsigned 0) (= carry 0)) (a29k-raise-trap cpu +trap-out-of-range+))
          (t (a29k-write-reg cpu rc res +sr-ipc+))))
  0)

(defun a29k-do-clz (v)
  (declare (type (unsigned-byte 32) v))
  (if (= v 0)
      32
      (let ((n 0))
        (declare (type (unsigned-byte 32) n))
        (loop while (and (< n 32) (zerop (logand v (ash #x80000000 (- n)))))
              do (setq n (+ n 1)))
        n)))

;;; ---- Helper macro to define both reg (rb) and imm (imm) forms ----

(defmacro def-a29k-ri (name (a b) &body body)
  (let ((imm-name (intern (concatenate 'string (symbol-name name) ".I") :isa.amd29k)))
    `(progn
       (defa29k ,name ()
         (let ((,a (a29k-read-reg cpu ra +sr-ipa+))
               (,b (a29k-read-reg cpu rb +sr-ipb+)))
           (declare (type (unsigned-byte 32) ,a ,b))
           ,@body))
       (defa29k ,imm-name ()
         (let ((,a (a29k-read-reg cpu ra +sr-ipa+))
               (,b (the (unsigned-byte 32) imm)))
           (declare (type (unsigned-byte 32) ,a ,b))
           ,@body)))))

;;; ---- Constants ----

(defa29k const ()
  (a29k-write-reg cpu ra (logior (ash (the (unsigned-byte 32) immh) 8) imml) +sr-ipa+))

(defa29k constn ()
  (a29k-write-reg cpu ra (logior #xFFFF0000 (ash (the (unsigned-byte 32) immh) 8) imml) +sr-ipa+))

(defa29k consth ()
  (let* ((lo (logand (a29k-read-reg cpu ra +sr-ipa+) #xFFFF))
         (hi (logior (ash (the (unsigned-byte 32) immh) 24) (ash (the (unsigned-byte 32) imml) 16))))
    (a29k-write-reg cpu ra (logior hi lo) +sr-ipa+)))

(defa29k consthz (:models (:am29050))
  (let ((hi (logior (ash (the (unsigned-byte 32) immh) 24) (ash (the (unsigned-byte 32) imml) 16))))
    (a29k-write-reg cpu ra hi +sr-ipa+)))

;;; ---- Addition & subtraction ----

(def-a29k-ri add    (a b) (a29k-do-add cpu rc a b 0 0 0))
(def-a29k-ri adds   (a b) (a29k-do-add cpu rc a b 0 1 0))
(def-a29k-ri addu   (a b) (a29k-do-add cpu rc a b 0 0 1))
(def-a29k-ri addc   (a b) (a29k-do-add cpu rc a b (a29k-alu-c cpu) 0 0))
(def-a29k-ri addcs  (a b) (a29k-do-add cpu rc a b (a29k-alu-c cpu) 1 0))
(def-a29k-ri addcu  (a b) (a29k-do-add cpu rc a b (a29k-alu-c cpu) 0 1))

(def-a29k-ri sub    (a b) (a29k-do-sub cpu rc a b 1 0 0))
(def-a29k-ri subs   (a b) (a29k-do-sub cpu rc a b 1 1 0))
(def-a29k-ri subu   (a b) (a29k-do-sub cpu rc a b 1 0 1))
(def-a29k-ri subc   (a b) (a29k-do-sub cpu rc a b (a29k-alu-c cpu) 0 0))
(def-a29k-ri subcs  (a b) (a29k-do-sub cpu rc a b (a29k-alu-c cpu) 1 0))
(def-a29k-ri subcu  (a b) (a29k-do-sub cpu rc a b (a29k-alu-c cpu) 0 1))

(def-a29k-ri subr   (a b) (a29k-do-sub cpu rc b a 1 0 0))
(def-a29k-ri subrs  (a b) (a29k-do-sub cpu rc b a 1 1 0))
(def-a29k-ri subru  (a b) (a29k-do-sub cpu rc b a 1 0 1))
(def-a29k-ri subrc  (a b) (a29k-do-sub cpu rc b a (a29k-alu-c cpu) 0 0))
(def-a29k-ri subrcs (a b) (a29k-do-sub cpu rc b a (a29k-alu-c cpu) 1 0))
(def-a29k-ri subrcu (a b) (a29k-do-sub cpu rc b a (a29k-alu-c cpu) 0 1))

;;; ---- Bitwise logic ----

(def-a29k-ri and  (a b) (a29k-write-reg cpu rc (logand a b) +sr-ipc+))
(def-a29k-ri andn (a b) (a29k-write-reg cpu rc (logand a (m32 (lognot b))) +sr-ipc+))
(def-a29k-ri or   (a b) (a29k-write-reg cpu rc (logior a b) +sr-ipc+))
(def-a29k-ri xor  (a b) (a29k-write-reg cpu rc (logxor a b) +sr-ipc+))
(def-a29k-ri xnor (a b) (a29k-write-reg cpu rc (m32 (lognot (logxor a b))) +sr-ipc+))
(def-a29k-ri nand (a b) (a29k-write-reg cpu rc (m32 (lognot (logand a b))) +sr-ipc+))
(def-a29k-ri nor  (a b) (a29k-write-reg cpu rc (m32 (lognot (logior a b))) +sr-ipc+))

(defa29k orn (:models (:am29050))
  (let ((a (a29k-read-reg cpu ra +sr-ipa+))
        (b (a29k-read-reg cpu rb +sr-ipb+)))
    (a29k-write-reg cpu rc (logior a (m32 (lognot b))) +sr-ipc+)))

(defa29k orn.i (:models (:am29050))
  (let ((a (a29k-read-reg cpu ra +sr-ipa+)))
    (a29k-write-reg cpu rc (logior a (m32 (lognot (the (unsigned-byte 32) imm)))) +sr-ipc+)))

;;; ---- Shifts, CLZ, extract, byte/halfword operations ----

(def-a29k-ri sll (a b)
  (let ((sh (logand b #x1F)))
    (a29k-write-reg cpu rc (m32 (ash a sh)) +sr-ipc+)))

(def-a29k-ri srl (a b)
  (let ((sh (logand b #x1F)))
    (a29k-write-reg cpu rc (ash a (- sh)) +sr-ipc+)))

(def-a29k-ri sra (a b)
  (let ((sh (logand b #x1F)))
    (a29k-write-reg cpu rc (m32 (ash (a29k-s32 a) (- sh))) +sr-ipc+)))

(defa29k clz ()
  (a29k-write-reg cpu rc (a29k-do-clz (a29k-read-reg cpu rb +sr-ipb+)) +sr-ipc+))

(defa29k clz.i ()
  (a29k-write-reg cpu rc (a29k-do-clz (the (unsigned-byte 32) imm)) +sr-ipc+))

(def-a29k-ri extract (a b)
  (let* ((fc (a29k-alu-fc cpu))
         (wide (logior (ash (the (unsigned-byte 64) a) 32) (the (unsigned-byte 64) b)))
         (res (the (unsigned-byte 32) (logand (ash wide (- fc 32)) #xFFFFFFFF))))
    (a29k-write-reg cpu rc res +sr-ipc+)))

(def-a29k-ri exbyte (a b)
  (let* ((sh (* (- 3 (a29k-alu-bp cpu)) 8))
         (byte (logand (ash a (- sh)) #xFF)))
    (a29k-write-reg cpu rc (logior (logand b #xFFFFFF00) byte) +sr-ipc+)))

(def-a29k-ri inbyte (a b)
  (let* ((sh (* (- 3 (a29k-alu-bp cpu)) 8))
         (mask (m32 (lognot (ash #xFF sh)))))
    (a29k-write-reg cpu rc (logior (logand a mask) (ash (logand b #xFF) sh)) +sr-ipc+)))

(def-a29k-ri exhw (a b)
  (let* ((sh (if (zerop (logand (a29k-alu-bp cpu) 2)) 16 0))
         (hw (logand (ash a (- sh)) #xFFFF)))
    (a29k-write-reg cpu rc (logior (logand b #xFFFF0000) hw) +sr-ipc+)))

(defa29k exhws ()
  (let* ((a (a29k-read-reg cpu ra +sr-ipa+))
         (sh (if (zerop (logand (a29k-alu-bp cpu) 2)) 16 0))
         (hw (logand (ash a (- sh)) #xFFFF))
         (res (if (not (zerop (logand hw #x8000))) (logior hw #xFFFF0000) hw)))
    (a29k-write-reg cpu rc res +sr-ipc+)))

(def-a29k-ri inhw (a b)
  (let* ((sh (if (zerop (logand (a29k-alu-bp cpu) 2)) 16 0))
         (mask (m32 (lognot (ash #xFFFF sh)))))
    (a29k-write-reg cpu rc (logior (logand a mask) (ash (logand b #xFFFF) sh)) +sr-ipc+)))

(def-a29k-ri cpbyte (a b)
  (let ((hit (or (= (logand a #xFF) (logand b #xFF))
                 (= (logand a #xFF00) (logand b #xFF00))
                 (= (logand a #xFF0000) (logand b #xFF0000))
                 (= (logand a #xFF000000) (logand b #xFF000000)))))
    (a29k-write-reg cpu rc (a29k-bool hit) +sr-ipc+)))

;;; ---- Integer comparisons (produce #x80000000 for true, 0 for false) ----

(def-a29k-ri cpeq  (a b) (a29k-write-reg cpu rc (a29k-bool (= a b)) +sr-ipc+))
(def-a29k-ri cpneq (a b) (a29k-write-reg cpu rc (a29k-bool (/= a b)) +sr-ipc+))
(def-a29k-ri cplt  (a b) (a29k-write-reg cpu rc (a29k-bool (< (a29k-s32 a) (a29k-s32 b))) +sr-ipc+))
(def-a29k-ri cpltu (a b) (a29k-write-reg cpu rc (a29k-bool (< a b)) +sr-ipc+))
(def-a29k-ri cple  (a b) (a29k-write-reg cpu rc (a29k-bool (<= (a29k-s32 a) (a29k-s32 b))) +sr-ipc+))
(def-a29k-ri cpleu (a b) (a29k-write-reg cpu rc (a29k-bool (<= a b)) +sr-ipc+))
(def-a29k-ri cpgt  (a b) (a29k-write-reg cpu rc (a29k-bool (> (a29k-s32 a) (a29k-s32 b))) +sr-ipc+))
(def-a29k-ri cpgtu (a b) (a29k-write-reg cpu rc (a29k-bool (> a b)) +sr-ipc+))
(def-a29k-ri cpge  (a b) (a29k-write-reg cpu rc (a29k-bool (>= (a29k-s32 a) (a29k-s32 b))) +sr-ipc+))
(def-a29k-ri cpgeu (a b) (a29k-write-reg cpu rc (a29k-bool (>= a b)) +sr-ipc+))

;;; ---- Multiply & divide (step instructions + Am29050/hardware full multiply/divide) ----

(defun a29k-mul-step (cpu rc a b is-signed is-last)
  "Am29000 single-bit multiply step (MUL / MULU / MULL) updating Q and RC"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rc is-signed is-last)
           (type (unsigned-byte 32) a b))
  (let* ((q (aref (a29k-sr cpu) +sr-q+))
         (q0 (logand q 1))
         (prev-c (a29k-alu-c cpu))
         (sum (if (= q0 1)
                  (if (and (/= is-signed 0) (/= is-last 0))
                      (- (the (signed-byte 64) (a29k-s32 a)) (the (signed-byte 64) (a29k-s32 b)))
                      (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b)))
                  (the (unsigned-byte 64) a)))
         (sum32 (the (unsigned-byte 32) (logand sum #xFFFFFFFF)))
         (cout (if (> sum #xFFFFFFFF) 1 0))
         (msb (if (/= is-signed 0)
                  (if (not (zerop (logand sum32 #x80000000))) #x80000000 0)
                  (if (or (/= cout 0) (/= prev-c 0)) #x80000000 0)))
         (new-q (logior (ash q -1) (ash (logand sum32 1) 31)))
         (res (logior (ash sum32 -1) msb)))
    (setf (aref (a29k-sr cpu) +sr-q+) new-q)
    (a29k-set-alu-flags cpu res cout 0)
    (a29k-write-reg cpu rc res +sr-ipc+))
  0)

(def-a29k-ri mul  (a b) (a29k-mul-step cpu rc a b 1 0))
(def-a29k-ri mulu (a b) (a29k-mul-step cpu rc a b 0 0))
(def-a29k-ri mull (a b) (a29k-mul-step cpu rc a b 1 1))

(defa29k multiply ()
  (let* ((a (a29k-s32 (a29k-read-reg cpu ra +sr-ipa+)))
         (b (a29k-s32 (a29k-read-reg cpu rb +sr-ipb+)))
         (p (* a b)))
    (setf (aref (a29k-sr cpu) +sr-q+) (the (unsigned-byte 32) (logand (ash p -32) #xFFFFFFFF)))
    (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand p #xFFFFFFFF)) +sr-ipc+)))

(defa29k multiplu ()
  (let* ((a (the (unsigned-byte 64) (a29k-read-reg cpu ra +sr-ipa+)))
         (b (the (unsigned-byte 64) (a29k-read-reg cpu rb +sr-ipb+)))
         (p (* a b)))
    (setf (aref (a29k-sr cpu) +sr-q+) (the (unsigned-byte 32) (logand (ash p -32) #xFFFFFFFF)))
    (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand p #xFFFFFFFF)) +sr-ipc+)))

(defa29k multm (:models (:am29050))
  (let* ((a (a29k-s32 (a29k-read-reg cpu ra +sr-ipa+)))
         (b (a29k-s32 (a29k-read-reg cpu rb +sr-ipb+)))
         (p (* a b)))
    (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand (ash p -32) #xFFFFFFFF)) +sr-ipc+)))

(defa29k multmu (:models (:am29050))
  (let* ((a (the (unsigned-byte 64) (a29k-read-reg cpu ra +sr-ipa+)))
         (b (the (unsigned-byte 64) (a29k-read-reg cpu rb +sr-ipb+)))
         (p (* a b)))
    (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand (ash p -32) #xFFFFFFFF)) +sr-ipc+)))

(defa29k divide ()
  (let ((a (a29k-s32 (a29k-read-reg cpu ra +sr-ipa+)))
        (b (a29k-s32 (a29k-read-reg cpu rb +sr-ipb+))))
    (if (= b 0)
        (a29k-raise-trap cpu +trap-out-of-range+)
        (let ((q (truncate a b))
              (r (rem a b)))
          (setf (aref (a29k-sr cpu) +sr-q+) (the (unsigned-byte 32) (logand r #xFFFFFFFF)))
          (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand q #xFFFFFFFF)) +sr-ipc+)))))

(defa29k dividu ()
  (let ((a (the (unsigned-byte 64) (a29k-read-reg cpu ra +sr-ipa+)))
        (b (the (unsigned-byte 64) (a29k-read-reg cpu rb +sr-ipb+))))
    (if (= b 0)
        (a29k-raise-trap cpu +trap-out-of-range+)
        (let ((q (truncate a b))
              (r (rem a b)))
          (setf (aref (a29k-sr cpu) +sr-q+) (the (unsigned-byte 32) (logand r #xFFFFFFFF)))
          (a29k-write-reg cpu rc (the (unsigned-byte 32) (logand q #xFFFFFFFF)) +sr-ipc+)))))

;;; Non-restoring divide step instructions (DIV0, DIV, DIVL, DIVREM)

(defun a29k-do-div0 (cpu rc b)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rc) (type (unsigned-byte 32) b))
  (let* ((q (aref (a29k-sr cpu) +sr-q+))
         (q31 (logand (ash q -31) 1))
         (res (if (= q31 1) #xFFFFFFFF 0)))
    (setf (aref (a29k-sr cpu) +sr-alu+)
          (logior (logand (aref (a29k-sr cpu) +sr-alu+) (m32 (lognot +alu-df+)))
                  (if (/= q31 (logand (ash b -31) 1)) +alu-df+ 0)))
    (a29k-write-reg cpu rc res +sr-ipc+))
  0)

(defun a29k-do-div-step (cpu rc a b)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rc) (type (unsigned-byte 32) a b))
  (let* ((q (aref (a29k-sr cpu) +sr-q+))
         (df (not (zerop (logand (aref (a29k-sr cpu) +sr-alu+) +alu-df+))))
         (shifted (logior (m32 (ash a 1)) (logand (ash q -31) 1)))
         (res (if df (m32 (+ shifted b)) (m32 (- shifted b))))
         (new-df (/= (logand (ash res -31) 1) (logand (ash b -31) 1)))
         (qbit (if new-df 0 1)))
    (setf (aref (a29k-sr cpu) +sr-q+) (logior (m32 (ash q 1)) qbit))
    (setf (aref (a29k-sr cpu) +sr-alu+)
          (logior (logand (aref (a29k-sr cpu) +sr-alu+) (m32 (lognot +alu-df+)))
                  (if new-df +alu-df+ 0)))
    (a29k-write-reg cpu rc res +sr-ipc+))
  0)

(defa29k div0   () (a29k-do-div0 cpu rc (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k div0.i () (a29k-do-div0 cpu rc (the (unsigned-byte 32) imm)))
(def-a29k-ri div    (a b) (a29k-do-div-step cpu rc a b))
(def-a29k-ri divl   (a b) (a29k-do-div-step cpu rc a b))
(def-a29k-ri divrem (a b)
  (let* ((df (not (zerop (logand (aref (a29k-sr cpu) +sr-alu+) +alu-df+))))
         (res (if df (m32 (+ a b)) a)))
    (a29k-write-reg cpu rc res +sr-ipc+)))
