;;;; aes-modes.lisp - AES-128/256 (FIPS-197) and the CBC, CTR, ECB and XTS modes over guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Content protection is mostly AES (the PS3's SELF metadata, sections,
;;;; NPDRM layer and disc sectors use 128- and 256-bit CBC, CTR and ECB; the
;;;; Switch's NCA headers XTS).
;;;;
;;;; One cipher context, held in globals: (aes-set-key ea bits) or
;;;; (aes-set-key-table table off bits) loads and expands a key,
;;;; (aes-set-iv ea) / (aes-set-iv-table table off) / (aes-set-iv-sector n)
;;;; the IV or counter. The modes then work in place on N bytes of guest
;;;; memory at EA; CBC and ECB take whole blocks, CTR any length, and both
;;;; CBC and CTR leave the IV ready to continue the stream. XTS
;;;; ([IEEE1619]) takes its two keys itself (AES-XTS, below).
;;;;
;;;; The state is 16 bytes in FIPS-197 input order: byte 4c + r is row r of
;;;; column c. The S-boxes and GF(2^8) products are src/core/crypto/aes.lisp's
;;;; ([FIPS197]).

(in-package :lib)

;;; ---- the context ---------------------------------------------------------------------

;; the round keys are words, a column each as the state's (aesstep.lisp); *AES-DRK* those of the equivalent inverse
;; cipher ([FIPS197] 5.3.5), made when a decryption first asks for them
(declaim (type (simple-array (unsigned-byte 8) (16)) *aes-state* *aes-iv*)
         (type (simple-array (unsigned-byte 8) (32)) *aes-key* *aes-xts-key*)
         (type (simple-array u32 (60)) *aes-rk* *aes-drk* *aes-xts-rk*)
         (type (unsigned-byte 8) *aes-rounds* *aes-drk-valid* *aes-xts-rounds*)
         (type (unsigned-byte 16) *aes-key-bits* *aes-xts-key-bits*))
(defparameter *aes-state* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-iv* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-key* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-xts-key* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-rk* (make-array 60 :element-type 'u32 :initial-element 0))
(defparameter *aes-drk* (make-array 60 :element-type 'u32 :initial-element 0))
(defparameter *aes-xts-rk* (make-array 60 :element-type 'u32 :initial-element 0))
(defparameter *aes-rounds* 10)
(defparameter *aes-drk-valid* 0)
(defparameter *aes-xts-rounds* 10)
(defparameter *aes-key-bits* 0)
(defparameter *aes-xts-key-bits* 0)

;; word I of a byte array, its first byte the lowest; and the array's words from START of WORDS
(defmacro aes-word (arr i)
  `(logior ,@(loop for k below 4 collect `(ash (the u32 (aref ,arr (+ (* 4 ,i) ,k))) ,(* 8 k)))))
(defmacro aes-put-words (arr &rest words)
  `(progn ,@(loop for w in words for i from 0
                  collect `(let ((w ,w))
                             (declare (type u32 w))
                             (setf ,@(loop for k below 4 append `((aref ,arr ,(+ (* 4 i) k)) (logand (ash w ,(* -8 k)) #xFF))))))))

(defun aes-expand-key (nk)
  "expand the NK-word key in *aes-key* (NK 4 or 8) into the round keys ([FIPS197] 5.2)"
  (declare (type (unsigned-byte 8) nk))
  (let ((rcon 1) (words (* 4 (+ nk 7))))
    (declare (type (unsigned-byte 8) rcon))
    (setq *aes-rounds* (+ nk 6)
          *aes-drk-valid* 0)
    (dotimes (i nk) (setf (aref *aes-rk* i) (aes-word *aes-key* i)))
    (loop for i from nk below words do
      (let ((w (aref *aes-rk* (- i 1))))
        (declare (type u32 w))
        (cond ((= (mod i nk) 0)
               (setq w (logxor (aes-sub-word (aes-rot-word w)) rcon)
                     rcon (aref *aes-mul2* rcon)))
              ((and (= nk 8) (= (mod i nk) 4)) (setq w (aes-sub-word w))))
        (setf (aref *aes-rk* i) (logxor (aref *aes-rk* (- i nk)) w))))))

(defun aes-set-key (ea bits)
  "load the BITS-bit key (128 or 256) at guest EA"
  (declare (type u32 ea) (type (unsigned-byte 16) bits))
  (let ((n (floor bits 8)) (same (if (= *aes-key-bits* bits) 1 0)))
    (declare (type u32 n) (type (unsigned-byte 1) same))
    (dotimes (i n)
      (let ((b (mem-read 8 (+ ea i))))
        (when (/= b (aref *aes-key* i))
          (setq same 0)
          (setf (aref *aes-key* i) b))))
    (when (= same 0)
      (setq *aes-key-bits* bits)
      (aes-expand-key (floor bits 32)))))

;; load a BITS-bit key from offset OFF of a compile-time table
(defmacro aes-set-key-table (table off bits)
  (let ((o (gensym "OFF")) (i (gensym "I")) (b (gensym "B")) (same (gensym "SAME")))
    `(let ((,o ,off) (,same (if (= *aes-key-bits* ,bits) 1 0)))
       (declare (type (unsigned-byte 1) ,same))
       (dotimes (,i ,(floor bits 8))
         (let ((,b (aref ,table (+ ,o ,i))))
           (when (/= ,b (aref *aes-key* ,i))
             (setq ,same 0)
             (setf (aref *aes-key* ,i) ,b))))
       (when (= ,same 0)
         (setq *aes-key-bits* ,bits)
         (aes-expand-key ,(floor bits 32))))))

(defun aes-set-iv (ea)
  (declare (type u32 ea))
  (dotimes (i 16) (setf (aref *aes-iv* i) (mem-read 8 (+ ea i)))))

(defmacro aes-set-iv-table (table off)
  (let ((o (gensym "OFF")) (i (gensym "I")))
    `(let ((,o ,off))
       (dotimes (,i 16) (setf (aref *aes-iv* ,i) (aref ,table (+ ,o ,i)))))))

(defun aes-set-iv-zero ()
  (dotimes (i 16) (setf (aref *aes-iv* i) 0)))

(defun aes-set-iv-sector (n)
  "the IV N as a big-endian 128-bit number (a disc sector's, say)"
  (declare (type u32 n))
  (aes-set-iv-zero)
  (dotimes (i 4) (setf (aref *aes-iv* (- 15 i)) (ldb (byte 8 (* 8 i)) n))))

;;; ---- the kernels ------------------------------------------------------------------------
;;;
;;; One text for every host: AES-ROUNDS (aesstep.lisp) takes the round that the build found among the host's
;;; instructions, and the tables where there is none. With an instruction eight blocks are under way at once, for its
;;; result takes some cycles in which others start; the tables have nothing to wait for.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun aes-block-names (n &optional (prefix "S"))
    "the variables of N blocks: a list of four for each"
    (loop repeat n collect (loop repeat 4 collect (gensym prefix))))
  (defun aes-block-binds (names forms)
    "bindings of the variables NAMES, lists as FORMS"
    (loop for n in names for f in forms append (mapcar #'list n f))))

;; BLOCKS at guest EA, each word through (FN word name-of-its-other ...), written back. OTHERS a list like BLOCKS
(defmacro aes-write-xor (ea blocks others)
  `(progn ,@(loop for b in blocks for o in others for i from 0
                  collect `(write-step-words (32 (+ ,ea ,(* 16 i))) ,@(mapcar (lambda (x y) `(logxor ,x ,y)) b o)))))

;; (aes-by (m left) form): FORM, a macrolet's (form m) for M blocks, while LEFT has them: eight at once where the host has a
;; round, then one by one
(define-step-macro aes-by (left some)
  `(progn
     (if-step (aes-round aes-key-sub aes-unround aes-key-unsub) (loop while (>= ,left 8) do (,some 8)) nil)
     (loop while (> ,left 0) do (,some 1))))

(define-kernel aes-encrypt-block (rk nr block)
  "the 16 bytes BLOCK encrypted in place"
  (declare (type (simple-array u32 (60)) rk) (type u32 nr) (type (simple-array (unsigned-byte 8) (16)) block))
  (let ((a (aes-word block 0)) (b (aes-word block 1)) (c (aes-word block 2)) (d (aes-word block 3)))
    (declare (type u32 a b c d))
    (aes-rounds ((a b c d)) rk nr)
    (aes-put-words block a b c d))
  nil)

;; N blocks at guest EA, each by itself (ECB)
(defmacro define-aes-ecb (name inverse)
  `(define-kernel ,name (rk nr ea n)
     (declare (type (simple-array u32 (60)) rk) (type u32 nr ea n))
     (let ((p ea) (left n))
       (declare (type u32 p left))
       (macrolet ((some-blocks (m)
                    (let* ((bs (aes-block-names m)))
                      `(with-step-words (32 p ,@(apply #'append bs))
                         (aes-rounds ,bs rk nr ,,inverse)
                         ,@(loop for b in bs for i from 0 collect `(write-step-words (32 (+ p ,(* 16 i))) ,@b))
                         (setq p (+ p ,(* 16 m)) left (- left ,m))))))
         (aes-by left some-blocks)))
     nil))
(define-aes-ecb aes-encrypt-blocks nil)
(define-aes-ecb aes-decrypt-blocks t)

(define-kernel aes-cbc-encrypt-blocks (rk nr iv ea n)
  "N blocks at guest EA, each with the one before it, IV before the first, which becomes the last"
  (declare (type (simple-array u32 (60)) rk) (type (simple-array (unsigned-byte 8) (16)) iv) (type u32 nr ea n))
  (let ((a (aes-word iv 0)) (b (aes-word iv 1)) (c (aes-word iv 2)) (d (aes-word iv 3)) (p ea))
    (declare (type u32 a b c d p))
    (dotimes (i n)
      (with-step-words (32 p w0 w1 w2 w3)
        (setq a (logxor a w0) b (logxor b w1) c (logxor c w2) d (logxor d w3)))
      (aes-rounds ((a b c d)) rk nr)
      (write-step-words (32 p) a b c d)
      (setq p (+ p 16)))
    (aes-put-words iv a b c d))
  nil)

(define-kernel aes-cbc-decrypt-blocks (rk nr iv ea n)
  "the other way: RK the inverse cipher's keys"
  (declare (type (simple-array u32 (60)) rk) (type (simple-array (unsigned-byte 8) (16)) iv) (type u32 nr ea n))
  (let ((a (aes-word iv 0)) (b (aes-word iv 1)) (c (aes-word iv 2)) (d (aes-word iv 3)) (p ea) (left n))
    (declare (type u32 a b c d p left))
    (macrolet ((some-blocks (m)
                 (let ((bs (aes-block-names m)) (ws (aes-block-names m "W")))
                   `(with-step-words (32 p ,@(apply #'append ws))
                      (let ,(aes-block-binds bs ws)
                        (declare (type u32 ,@(apply #'append bs)))
                        (aes-rounds ,bs rk nr t)
                        (aes-write-xor p ,bs ,(cons '(a b c d) ws)))
                      (setq ,@(mapcan #'list '(a b c d) (car (last ws))) p (+ p ,(* 16 m)) left (- left ,m))))))
      (aes-by left some-blocks))
    (aes-put-words iv a b c d))
  nil)

;; the M blocks at guest EA XORed with the key stream of the counter whose words are C0, C1, C2 as they stand in memory and
;; C3, a number, which goes on by M; the others do not hear of a carry
(define-step-macro aes-ctr-some ((c0 c1 c2 c3) rk nr m ea)
  (let ((bs (aes-block-names m)) (ws (aes-block-names m "W")))
    `(let ,(aes-block-binds bs (loop for i below m collect `(,c0 ,c1 ,c2 (bswap 32 (wrap 32 (+ ,c3 ,i))))))
       (declare (type u32 ,@(apply #'append bs)))
       (aes-rounds ,bs ,rk ,nr)
       (with-step-words (32 ,ea ,@(apply #'append ws))
         (aes-write-xor ,ea ,bs ,ws))
       (setq ,c3 (wrap 32 (+ ,c3 ,m))))))

(define-kernel aes-ctr-blocks (rk nr iv ea n)
  "N blocks at guest EA XORed with the key stream of the counter IV, a big-endian number, which goes on by N"
  (declare (type (simple-array u32 (60)) rk) (type (simple-array (unsigned-byte 8) (16)) iv) (type u32 nr ea n))
  (let ((c0 (aes-word iv 0)) (c1 (aes-word iv 1)) (c2 (aes-word iv 2)) (c3 (bswap 32 (aes-word iv 3))) (p ea) (left n))
    (declare (type u32 c0 c1 c2 c3 p left))
    (macrolet ((one ()
                 `(progn
                    (aes-ctr-some (c0 c1 c2 c3) rk nr 1 p)
                    (setq p (+ p 16) left (- left 1))
                    (when (= c3 0)
                      (setq c2 (bswap 32 (wrap 32 (+ (bswap 32 c2) 1))))
                      (when (= c2 0)
                        (setq c1 (bswap 32 (wrap 32 (+ (bswap 32 c1) 1))))
                        (when (= c1 0) (setq c0 (bswap 32 (wrap 32 (+ (bswap 32 c0) 1))))))))))
      (if-step (aes-round aes-key-sub)
        (loop while (>= left 8) do
          (if (<= c3 #xFFFFFFF7)
              (progn (aes-ctr-some (c0 c1 c2 c3) rk nr 8 p) (setq p (+ p 128) left (- left 8)))
              (one)))
        nil)
      (loop while (> left 0) do (one)))
    (aes-put-words iv c0 c1 c2 (bswap 32 c3)))
  nil)

;; N blocks at guest EA between two XORs with the tweak ([IEEE1619] 5.3), which goes on by x for each: times x in GF(2^128),
;; x^128 = x^7 + x^2 + x + 1, the bytes little-endian
(defmacro define-aes-xts (name inverse)
  `(define-kernel ,name (rk nr tweak ea n)
     (declare (type (simple-array u32 (60)) rk) (type (simple-array (unsigned-byte 8) (16)) tweak) (type u32 nr ea n))
     (let ((lo (logior (the u64 (aes-word tweak 0)) (ash (the u64 (aes-word tweak 1)) 32)))
           (hi (logior (the u64 (aes-word tweak 2)) (ash (the u64 (aes-word tweak 3)) 32))) (p ea) (left n))
       (declare (type u64 lo hi) (type u32 p left))
       (macrolet ((tweaks (names &body body)
                    `(let (,@(mapcar (lambda (v) (list v 0)) (apply #'append names)))
                       (declare (type u32 ,@(apply #'append names)))
                       ,@(loop for (a b c d) in names
                               collect `(setq ,a (wrap 32 lo) ,b (wrap 32 (ash lo -32)) ,c (wrap 32 hi) ,d (wrap 32 (ash hi -32)))
                               collect `(let ((out (ash hi -63)))
                                          (declare (type u64 out))
                                          (setq hi (logior (wrap 64 (ash hi 1)) (ash lo -63))
                                                lo (logxor (wrap 64 (ash lo 1)) (* out #x87)))))
                       ,@body))
                  (some-blocks (m)
                    (let ((bs (aes-block-names m)) (ws (aes-block-names m "W")) (ts (aes-block-names m "T")))
                      `(tweaks ,ts
                         (with-step-words (32 p ,@(apply #'append ws))
                           (let ,(aes-block-binds bs (mapcar (lambda (w x) (mapcar (lambda (a b) `(logxor ,a ,b)) w x)) ws ts))
                             (declare (type u32 ,@(apply #'append bs)))
                             (aes-rounds ,bs rk nr ,,inverse)
                             (aes-write-xor p ,bs ,ts)))
                         (setq p (+ p ,(* 16 m)) left (- left ,m))))))
         (aes-by left some-blocks))
       (aes-put-words tweak (wrap 32 lo) (wrap 32 (ash lo -32)) (wrap 32 hi) (wrap 32 (ash hi -32))))
     nil))
(define-aes-xts aes-xts-encrypt-blocks nil)
(define-aes-xts aes-xts-decrypt-blocks t)

(defun aes-ensure-drk ()
  "*AES-DRK* of the current key: the round keys from the last to the first, all but these two through InvMixColumns"
  (when (= *aes-drk-valid* 0)
    (let ((nr *aes-rounds*))
      (declare (type u32 nr))
      (dotimes (r (+ nr 1))
        (let* ((from (* 4 (- nr r))) (to (* 4 r))
               (a (aref *aes-rk* from)) (b (aref *aes-rk* (+ from 1))) (c (aref *aes-rk* (+ from 2))) (d (aref *aes-rk* (+ from 3))))
          (declare (type u32 from to a b c d))
          (when (and (> r 0) (< r nr)) (multiple-value-setq (a b c d) (aes-unmix a b c d)))
          (setf (aref *aes-drk* to) a (aref *aes-drk* (+ to 1)) b (aref *aes-drk* (+ to 2)) c (aref *aes-drk* (+ to 3)) d)))
      (setq *aes-drk-valid* 1))))

(defun aes-encrypt-state () "*AES-STATE* encrypted" (aes-encrypt-block *aes-rk* *aes-rounds* *aes-state*))

;;; ---- modes over guest memory ---------------------------------------------------------------

(defun aes-ecb-encrypt (ea n)
  (declare (type u32 ea n))
  (aes-encrypt-blocks *aes-rk* *aes-rounds* ea (floor n 16)))

(defun aes-ecb-decrypt (ea n)
  (declare (type u32 ea n))
  (aes-ensure-drk)
  (aes-decrypt-blocks *aes-drk* *aes-rounds* ea (floor n 16)))

(defun aes-cbc-encrypt (ea n)
  (declare (type u32 ea n))
  (aes-cbc-encrypt-blocks *aes-rk* *aes-rounds* *aes-iv* ea (floor n 16)))

(defun aes-cbc-decrypt (ea n)
  (declare (type u32 ea n))
  (aes-ensure-drk)
  (aes-cbc-decrypt-blocks *aes-drk* *aes-rounds* *aes-iv* ea (floor n 16)))

(defun aes-ctr (ea n)
  "XOR N bytes at EA with the key stream of the counter in *aes-iv*
   (encryption and decryption are the same); the counter moves on by one
   per block started"
  (declare (type u32 ea n))
  (let ((whole (logand n #xFFFFFFF0)))
    (declare (type u32 whole))
    (aes-ctr-blocks *aes-rk* *aes-rounds* *aes-iv* ea (ash n -4))
    (when (< whole n)
      (dotimes (i 16) (setf (aref *aes-state* i) (aref *aes-iv* i)))
      (aes-encrypt-state)
      (dotimes (i (- n whole))
        (mem-write 8 (+ ea whole i) (logxor (mem-read 8 (+ ea whole i)) (aref *aes-state* i))))
      (let ((carry 1))
        (declare (type u32 carry))
        (dotimes (i 16)
          (setq carry (+ (aref *aes-iv* (- 15 i)) carry))
          (setf (aref *aes-iv* (- 15 i)) (logand carry #xFF))
          (setq carry (ash carry -8)))))))

;;; ---- XTS ([IEEE1619]) ---------------------------------------------------------------------
;;;
;;; A data unit (a sector) of SIZE bytes, whole blocks: its tweak, the sector's
;;; number as 16 bytes, encrypted with the second key (T); block J of the
;;; sector is decrypted (or encrypted) with the first key between two XORs
;;; with T times x^J in GF(2^128) (x^128 + x^7 + x^2 + x + 1, the bytes
;;; little-endian: a shift left by one bit, 87h into byte 0 when bit 127 falls
;;; out). IEEE 1619 writes the number little-endian; the Switch's NCA headers
;;; and its eMMC write it big-endian ([SWITCHBREW] "NCA"): BIG 1.

(declaim (type (simple-array (unsigned-byte 8) (16)) *aes-xts-t*))
(defparameter *aes-xts-t* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun aes-xts-set-tweak-key (ea bits)
  "Cache the BITS-bit XTS tweak key at guest EA into *aes-xts-rk*."
  (declare (type u32 ea) (type (unsigned-byte 16) bits))
  (let ((n (floor bits 8)) (same (if (= *aes-xts-key-bits* bits) 1 0)))
    (declare (type u32 n) (type (unsigned-byte 1) same))
    (dotimes (i n)
      (let ((b (mem-read 8 (+ ea i))))
        (when (/= b (aref *aes-xts-key* i))
          (setq same 0)
          (setf (aref *aes-xts-key* i) b))))
    (when (= same 0)
      (aes-set-key ea bits)
      (setq *aes-xts-key-bits* bits
            *aes-xts-rounds* *aes-rounds*)
      (dotimes (i 60)
        (setf (aref *aes-xts-rk* i) (aref *aes-rk* i))))))

(defun aes-xts-tweak-cached (sector big)
  "Compute *AES-XTS-T* for SECTOR using the cached tweak key in *aes-xts-rk*."
  (declare (type u64 sector) (type u32 big))
  (dotimes (i 16) (setf (aref *aes-xts-t* i) 0))
  (dotimes (i 8) (setf (aref *aes-xts-t* (if (= big 1) (- 15 i) i)) (ldb (byte 8 (* 8 i)) sector)))
  (aes-encrypt-block *aes-xts-rk* *aes-xts-rounds* *aes-xts-t*))

(defun aes-xts-tweak (key sector big)
  "*AES-XTS-T*: the tweak of SECTOR (BIG 1: its number big-endian), encrypted with the second key at KEY + 16"
  (declare (type u32 key big) (type u64 sector))
  (aes-xts-set-tweak-key (+ key 16) 128)
  (aes-xts-tweak-cached sector big))

(defun aes-xts-bits (key bits ea n sector size big decrypt)
  "AES-XTS over N bytes (whole sectors of SIZE bytes from SECTOR) with two BITS-bit keys
   (128 or 256) at KEY (data key, then tweak key); BIG 1: sector number big-endian."
  (declare (type u32 key ea n size big decrypt) (type (unsigned-byte 16) bits) (type u64 sector))
  (when (or (= size 0) (< n size)) (return-from aes-xts-bits nil))
  (let ((blocks (ash size -4)))
    (declare (type u32 blocks))
    (aes-xts-set-tweak-key (+ key (floor bits 8)) bits)
    (aes-set-key key bits)
    (when (= decrypt 1) (aes-ensure-drk))
    (dotimes (s (floor n size))
      (let ((p (+ ea (* s size))))
        (declare (type u32 p))
        (aes-xts-tweak-cached (+ sector s) big)
        (if (= decrypt 1)
            (aes-xts-decrypt-blocks *aes-drk* *aes-rounds* *aes-xts-t* p blocks)
            (aes-xts-encrypt-blocks *aes-rk* *aes-rounds* *aes-xts-t* p blocks))))))

(defun aes-xts (key ea n sector size big decrypt)
  "the N bytes at EA, whole sectors of SIZE bytes from SECTOR, decrypted (DECRYPT 1) or encrypted in place with the
   two 128-bit keys at KEY (the data's, then the tweak's); BIG 1: the sector's number big-endian"
  (declare (type u32 key ea n size big decrypt) (type u64 sector))
  (aes-xts-bits key 128 ea n sector size big decrypt))
