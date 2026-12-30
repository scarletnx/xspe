;;;; cpacf.lisp - the message-security assist: AES in its modes, the SHA and GHASH digests, their queries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 7 (each instruction's section) and [FIPS197], [FIPS180], [SP800-38A] (the modes), NIST SP 800-38B
;;;; (CMAC), [SP800-38D] (GCM) and [IEEE1619] (XTS). A function that the query does not show is not installed, and asking for
;;;; it is a specification exception, as the architecture says. Not installed here: DEA and TDEA, the functions with an
;;;; encrypted key (they need the wrapping-key registers), SHA-3 and SHAKE, HMAC, the full-XTS functions, the random
;;;; numbers, the elliptic curves, and the authentication information of a query (a model's firmware level).
;;;;
;;;; An instruction does at most 4096 bytes and then ends with condition code 3; the program branches back to it. The
;;;; AES state is core's (byte I at bits 8I); GHASH's is the number whose leftmost bit is the block's first.

(in-package :isa.s390)

;;; ---- AES --------------------------------------------------------------------

(deftype aes-keys () '(simple-array (unsigned-byte 32) (60)))
(defmacro aes-rounds (bytes) "Nr, for a key of BYTES" `(+ (ash ,bytes -2) 6))
(defmacro round-key (ks r)
  `(logior (aref ,ks (* 4 ,r)) (ash (aref ,ks (+ (* 4 ,r) 1)) 32) (ash (aref ,ks (+ (* 4 ,r) 2)) 64)
           (ash (aref ,ks (+ (* 4 ,r) 3)) 96)))

(defun aes-expand (ks bytes k0 k1)
  "the key schedule ([FIPS197] 5.2) of the key K0 K1, 16 bytes each in the state's order"
  (declare (type aes-keys ks) (type u8 bytes) (type u128 k0 k1))
  (let ((nk (ash bytes -2)) (rcon 1))
    (declare (type u8 nk) (type u16 rcon))
    (dotimes (i 4) (setf (aref ks i) (wrap 32 (ash k0 (* -32 i)))))
    (dotimes (i (- nk 4)) (setf (aref ks (+ 4 i)) (wrap 32 (ash k1 (* -32 i)))))
    (dotimes (j (- (* 4 (+ (aes-rounds bytes) 1)) nk))
      (let* ((i (+ j nk)) (x (aref ks (- i 1))))
        (declare (type u32 x) (type u8 i))
        (cond ((= (rem i nk) 0)
               (setq x (logxor (aes-sub-word (aes-rot-word x)) rcon)
                     rcon (if (= rcon #x80) #x1B (ash rcon 1))))
              ((and (= nk 8) (= (rem i 8) 4)) (setq x (aes-sub-word x))))
        (setf (aref ks i) (logxor (aref ks (- i nk)) x))))
    0))

(defun aes-cipher (ks nr x)
  (declare (type aes-keys ks) (type u8 nr) (type u128 x))
  (let ((s (logxor x (round-key ks 0))))
    (declare (type u128 s))
    (dotimes (i (- nr 1)) (setq s (logxor (aes-mix-columns (aes-shift-rows (aes-sub-bytes s))) (round-key ks (+ i 1)))))
    (logxor (aes-shift-rows (aes-sub-bytes s)) (round-key ks nr))))
(defun aes-decipher (ks nr x)
  (declare (type aes-keys ks) (type u8 nr) (type u128 x))
  (let ((s (logxor x (round-key ks nr))))
    (declare (type u128 s))
    (dotimes (i (- nr 1))
      (setq s (aes-inv-mix-columns (logxor (aes-inv-sub-bytes (aes-inv-shift-rows s)) (round-key ks (- nr i 1))))))
    (logxor (aes-inv-sub-bytes (aes-inv-shift-rows s)) (round-key ks 0))))

(defun xts-double (x)
  "X times 2 in the field of XTS, whose elements are little-endian ([IEEE1619] 5.2)"
  (declare (type u128 x))
  (logxor (wrap 128 (ash x 1)) (if (= (bit-at x 127) 1) #x87 0)))
(defun xts-mul (a b)
  "A times B in the field of XTS"
  (declare (type u128 a b))
  (let ((r 0))
    (declare (type u128 r))
    (dotimes (i 128) (setq r (xts-double r)) (when (= (bit-at b (- 127 i)) 1) (setq r (logxor r a))))
    r))
(defun gcm-mul (x h)
  "X times H in GCM's field ([SP800-38D] 6.3): the leftmost bit is the coefficient of one"
  (declare (type u128 x h))
  (let ((z 0) (v h))
    (declare (type u128 z v))
    (dotimes (i 128)
      (when (= (bit-at x (- 127 i)) 1) (setq z (logxor z v)))
      (setq v (logxor (ash v -1) (if (= (logand v 1) 1) (ash #xE1 120) 0))))
    z))

;;; ---- Digests ----------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun prime-cube-roots ()
    "the first 64 bits of the fractions of the cube roots of the first 80 primes ([FIPS180] 4.2.3); their first 32
     bits are SHA-256's constants (4.2.2)"
    (let ((v (make-array 80 :element-type '(unsigned-byte 64))) (n 0) (p 2))
      (loop while (< n 80) do
        (when (loop for d from 2 below p never (= (mod p d) 0))
          (let ((lo 0) (hi (ash p 64)) (cube (ash p 192)))
            (loop while (> (- hi lo) 1) do
              (let ((m (ash (+ lo hi) -1))) (if (<= (* m m m) cube) (setq lo m) (setq hi m))))
            (setf (aref v n) (ldb (byte 64 0) lo)) (incf n)))
        (incf p))
      v)))
(defvar *sha-k* (let ((v (make-array 80 :element-type '(unsigned-byte 64))) (k (prime-cube-roots)))
                  (dotimes (i 80 v) (setf (aref v i) (aref k i)))))

(deftype sha-block () '(simple-array (unsigned-byte 64) (80)))
(deftype sha-state () '(simple-array (unsigned-byte 64) (8)))
(defmacro sha-xor (w x a b c &optional shift)
  "the functions Sigma and sigma: three rotations of the W-bit X to the right, or with SHIFT the third a shift"
  `(let ((y ,x)) (declare (type (unsigned-byte ,w) y))
     (logxor (rotr ,w y ,a) (rotr ,w y ,b) ,(if shift `(ash y ,(- c)) `(rotr ,w y ,c)))))

(defun sha1-digest (h w)
  "one block W of sixteen words into H ([FIPS180] 6.1.2)"
  (declare (type sha-state h) (type sha-block w))
  (dotimes (j 64)
    (let ((x (wrap 32 (logxor (aref w (+ j 13)) (aref w (+ j 8)) (aref w (+ j 2)) (aref w j)))))
      (declare (type u32 x))
      (setf (aref w (+ j 16)) (rotl 32 x 1))))
  (let ((a (wrap 32 (aref h 0))) (b (wrap 32 (aref h 1))) (c (wrap 32 (aref h 2))) (d (wrap 32 (aref h 3)))
        (e (wrap 32 (aref h 4))))
    (declare (type u32 a b c d e))
    (dotimes (i 80)
      (let* ((f (cond ((< i 20) (+ (logior (logand b c) (logand (logxor b #xFFFFFFFF) d)) #x5A827999))
                      ((< i 40) (+ (logxor b c d) #x6ED9EBA1))
                      ((< i 60) (+ (logior (logand b c) (logand b d) (logand c d)) #x8F1BBCDC))
                      (t (+ (logxor b c d) #xCA62C1D6))))
             (x (wrap 32 (+ (rotl 32 a 5) f e (aref w i)))))
        (declare (type u64 f) (type u32 x))
        (setq e d d c c (rotl 32 b 30) b a a x)))
    (setf (aref h 0) (wrap 32 (+ (aref h 0) a)) (aref h 1) (wrap 32 (+ (aref h 1) b)) (aref h 2) (wrap 32 (+ (aref h 2) c))
          (aref h 3) (wrap 32 (+ (aref h 3) d)) (aref h 4) (wrap 32 (+ (aref h 4) e)))
    0))

(defmacro def-sha2 (name w rounds sig0 sig1 sum0 sum1)
  "[FIPS180] 6.2.2 and 6.4.2: words of W bits"
  `(defun ,name (h w)
     "one block W of sixteen words into H"
     (declare (type sha-state h) (type sha-block w))
     (dotimes (j ,(- rounds 16))
       (setf (aref w (+ j 16))
             (wrap ,w (+ (sha-xor ,w (wrap ,w (aref w (+ j 14))) ,@sig1 t) (aref w (+ j 9))
                         (sha-xor ,w (wrap ,w (aref w (+ j 1))) ,@sig0 t) (aref w j)))))
     (let (,@(loop for v in '(a b c d e f g i) for n from 0 collect `(,v (wrap ,w (aref h ,n)))))
       (declare (type (unsigned-byte ,w) a b c d e f g i))
       (dotimes (k ,rounds)
         (let* ((x (wrap ,w (+ i (sha-xor ,w e ,@sum1) (logxor (logand e f) (logand (logxor e ,(1- (ash 1 w))) g))
                               (ash (aref *sha-k* k) ,(- w 64)) (aref w k))))
                (y (wrap ,w (+ (sha-xor ,w a ,@sum0) (logxor (logand a b) (logand a c) (logand b c))))))
           (declare (type (unsigned-byte ,w) x y))
           (setq i g g f f e e (wrap ,w (+ d x)) d c c b b a a (wrap ,w (+ x y)))))
       ,@(loop for v in '(a b c d e f g i) for n from 0 collect `(setf (aref h ,n) (wrap ,w (+ (aref h ,n) ,v))))
       0)))
(def-sha2 sha256-digest 32 64 (7 18 3) (17 19 10) (2 13 22) (6 11 25))
(def-sha2 sha512-digest 64 80 (1 8 7) (19 61 6) (28 34 39) (14 18 41))

;;; ---- What the instructions share --------------------------------------------

(defmacro be128 (a) "the 16 bytes at A as a number"
  `(let ((ad ,a)) (declare (type u64 ad)) (logior (ash (mem 64 ad) 64) (mem 64 (ea+ ad 8)))))
(defmacro set-be128 (a v)
  `(let ((ad ,a) (x ,v)) (declare (type u64 ad) (type u128 x))
     (probe-store ad 16)
     (set-mem 64 ad (bit-field x 64 64)) (set-mem 64 (ea+ ad 8) (wrap 64 x))))
(defmacro le128 (a) "the 16 bytes at A as an AES state" `(let ((be (be128 ,a))) (declare (type u128 be)) (bswap 128 be)))
(defmacro set-le128 (a v) `(let ((le ,v)) (declare (type u128 le)) (set-be128 ,a (bswap 128 le))))

(defmacro cpacf-reg (r) `(when (or (= ,r 0) (= (logand ,r 1) 1)) (raise :specification)))
(defmacro with-function (codes &body body)
  "the function code FC of general register 0, with the modifier M: 0 stores which are installed, 0 and CODES; else BODY
   with the parameter block's address PB"
  (let ((status (reduce #'logior (mapcar (lambda (c) (ash 1 (- 127 c))) (cons 0 codes)))))
    `(let ((fc (logand (g32 0) 127)) (m (bit-at (g32 0) 7)) (pb (la-of 1)))
       (declare (type u8 fc) (type u1 m) (type u64 pb) (ignorable m))
       (cond ((= fc 0) (with-ar 1 (probe-store pb 16) (set-be128 pb ,status)) (set-cc 0))
             ((= (bit-at ,status (- 127 fc)) 0) (raise :specification))
             (t ,@body)))))
(defmacro key-bytes () "the key length that the function code has: 16, 24 or 32"
  '(case fc ((18 50) 16) (19 24) (t 32)))
(defmacro with-aes-key ((offset) &body body)
  "the key at OFFSET of the parameter block expanded as KS, NR rounds"
  `(let ((ks (make-array 60 :element-type '(unsigned-byte 32) :initial-element 0)) (kb (key-bytes)) (at (ea+ pb ,offset)))
     (declare (type u8 kb) (type u64 at))
     (let ((nr (aes-rounds kb))
           (k0 (with-ar 1 (le128 at)))
           (k1 0))
       (declare (type u8 nr) (type u128 k0 k1))
       (when (= kb 24) (setq k1 (bswap 64 (with-ar 1 (mem 64 (ea+ at 16))))))
       (when (= kb 32) (setq k1 (with-ar 1 (le128 (ea+ at 16)))))
       (aes-expand ks kb k0 k1)
       ,@body)))
(defmacro enc (x) `(aes-cipher ks nr ,x))
(defmacro dec (x) `(aes-decipher ks nr ,x))

(defmacro def-cipher (name (codes &key third (cv t) (cv-at 0) (key-at 16)) doc &body body)
  "BODY gives the block Y of the block X at the second operand, with the chaining value CV, which is kept at CV-AT of the
   parameter block; THIRD: a third operand, whose block is C. The length is a multiple of 16"
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (cpacf-reg r1) (cpacf-reg r2) ,@(when third '((cpacf-reg r3)))
     (with-function ,codes
       (a64 ((n (len-of (odd r2))) (a1 (la-of r1)) (a2 (la-of r2)) ,@(when third '((a3 (la-of r3)))) (todo (min n +unit+)))
         (when (/= (logand n 15) 0) (raise :specification))
         (when (> n 0)
           (with-aes-key (,key-at)
             (let (,@(when cv `((cv (with-ar 1 (le128 (ea+ pb ,cv-at)))))))
               ,@(when cv '((declare (type u128 cv))))
               (with-ar r2 (probe-fetch a2 todo)) (with-ar r1 (probe-store a1 todo))
               ,@(when third '((with-ar r3 (probe-fetch a3 todo))))
               (dotimes (k (ash todo -4))
                 (let ((x (with-ar r2 (le128 a2))) (y 0) ,@(when third '((c (with-ar r3 (le128 a3))))))
                   (declare (type u128 x y ,@(when third '(c))))
                   ,@body
                   (with-ar r1 (set-le128 a1 y)))
                 (step+ a1 16) (step+ a2 16) ,@(when third '((step+ a3 16))))
               ,@(when cv `((with-ar 1 (set-le128 (ea+ pb ,cv-at) cv))))))
           ,@(when third '((set-la r3 a3)))
           (set-la r1 a1) (set-la r2 a2) (set-len (odd r2) (- n todo)))
         (set-cc (if (= n todo) 0 3))))))

;;; ---- The ciphers ------------------------------------------------------------

;; AES alone (18-20) and XTS (50, 52), whose parameter follows the key; the plain functions have no such field
(defs390 km (:since :zarch) (:doc "Cipher Message")
  (cpacf-reg r1) (cpacf-reg r2)
  (with-function (18 19 20 50 52)
    (a64 ((n (len-of (odd r2))) (a1 (la-of r1)) (a2 (la-of r2)) (todo (min n +unit+)))
      (when (/= (logand n 15) 0) (raise :specification))
      (when (> n 0)
        (with-aes-key (0)
          (let* ((xts (b2i (>= fc 50))) (tw (if (= xts 1) (with-ar 1 (le128 (ea+ pb kb))) 0)))
            (declare (type u1 xts) (type u128 tw))
            (with-ar r2 (probe-fetch a2 todo)) (with-ar r1 (probe-store a1 todo))
            (dotimes (k (ash todo -4))
              (let ((x (logxor (with-ar r2 (le128 a2)) tw)))
                (declare (type u128 x))
                (with-ar r1 (set-le128 a1 (logxor tw (if (= m 0) (enc x) (dec x))))))
              (when (= xts 1) (setq tw (xts-double tw)))
              (step+ a1 16) (step+ a2 16))
            (when (= xts 1) (with-ar 1 (set-le128 (ea+ pb kb) tw)))))
        (set-la r1 a1) (set-la r2 a2) (set-len (odd r2) (- n todo)))
      (set-cc (if (= n todo) 0 3)))))

(def-cipher kmc ((18 19 20)) "Cipher Message with Chaining"
  (if (= m 0) (setq y (enc (logxor x cv)) cv y) (setq y (logxor (dec x) cv) cv x)))
(def-cipher kmo ((18 19 20)) "Cipher Message with Output Feedback" (setq cv (enc cv) y (logxor x cv)))
(def-cipher kmctr ((18 19 20) :third t :cv nil :key-at 0) "Cipher Message with Counter" (setq y (logxor x (enc c))))

;; cipher feedback of S bytes, bits 32-39 of general register 0: the chaining value shifts them in at its end
(defs390 kmf (:since :zarch) (:doc "Cipher Message with Cipher Feedback")
  (cpacf-reg r1) (cpacf-reg r2)
  (with-function (18 19 20)
    (a64 ((n (len-of (odd r2))) (a1 (la-of r1)) (a2 (la-of r2)) (s (bit-field (g32 0) 24 8)))
      (when (or (= s 0) (> s 16) (/= (rem n s) 0)) (raise :specification))
      (let ((todo (if (<= n +unit+) n (* s (floor +unit+ s)))))
        (declare (type u64 todo))
        (when (> n 0)
          (with-aes-key (16)
            (let ((cv (with-ar 1 (le128 pb))))
              (declare (type u128 cv))
              (with-ar r2 (probe-fetch a2 todo)) (with-ar r1 (probe-store a1 todo))
              (dotimes (k (floor todo s))
                (let ((pad (enc cv)) (fed 0))
                  (declare (type u128 pad fed))
                  (dotimes (j s)
                    (let* ((x (with-ar r2 (mem 8 a2))) (y (logxor x (wrap 8 (ash pad (* -8 j))))))
                      (declare (type u8 x y))
                      (setq fed (logior fed (wrap 128 (ash (if (= m 0) y x) (* 8 j)))))
                      (with-ar r1 (set-mem 8 a1 y)) (step+ a1 1) (step+ a2 1)))
                  (setq cv (if (= s 16) fed (logior (ash cv (* -8 s)) (wrap 128 (ash fed (* 8 (- 16 s)))))))))
              (with-ar 1 (set-le128 pb cv))))
          (set-la r1 a1) (set-la r2 a2) (set-len (odd r2) (- n todo)))
        (set-cc (if (= n todo) 0 3))))))

;;; ---- Authentication ---------------------------------------------------------

(defs390 kmac (:since :zarch) (:doc "Compute Message Authentication Code")
  (cpacf-reg r2)
  (with-function (18 19 20)
    (a64 ((n (len-of (odd r2))) (a2 (la-of r2)) (todo (min n +unit+)))
      (when (/= (logand n 15) 0) (raise :specification))
      (when (> n 0)
        (with-aes-key (16)
          (let ((cv (with-ar 1 (le128 pb))))
            (declare (type u128 cv))
            (with-ar 1 (probe-store pb 16)) (with-ar r2 (probe-fetch a2 todo))
            (dotimes (k (ash todo -4)) (setq cv (enc (logxor cv (with-ar r2 (le128 a2))))) (step+ a2 16))
            (with-ar 1 (set-le128 pb cv))))
        (set-la r2 a2) (set-len (odd r2) (- n todo)))
      (set-cc (if (= n todo) 0 3)))))

(defmacro pad-block (a n)
  "the N bytes at A (0 to 15) and zeros, as a number; no more is fetched"
  `(let ((r 0)) (declare (type u128 r))
     (dotimes (j 16) (setq r (logior (wrap 128 (ash r 8)) (if (< j ,n) (mem 8 (ea+ ,a j)) 0))))
     r))

;; GCM ([SP800-38D] 7.1), in the parameter block of figure 7-90: the counter at 12, the tag at 16, the hash subkey at 32,
;; the two lengths in bits at 48, the initial counter at 64, the key at 80. Bits 53-55 of general register 0: HS the
;; subkey is there, LAAD and LPC the third and the second operand are the last of theirs
(defs390 kma (:since :zarch) (:doc "Cipher Message with Authentication")
  (cpacf-reg r1) (cpacf-reg r2) (cpacf-reg r3)
  (when (or (= r3 r1) (= r3 r2)) (raise :specification))
  (with-function (18 19 20)
    (a64 ((n (len-of (odd r2))) (a1 (la-of r1)) (a2 (la-of r2)) (an (len-of (odd r3))) (a3 (la-of r3)) (room +unit+)
          (hs (bit-at (g32 0) 10)) (laad (bit-at (g32 0) 9)) (lpc (bit-at (g32 0) 8)) (cc 0))
      (when (and (= lpc 1) (= laad 0)) (raise :specification))
      (with-aes-key (80)
        (let ((h (with-ar 1 (be128 (ea+ pb 32))))
              (tag (with-ar 1 (be128 (ea+ pb 16))))
              (j0 (with-ar 1 (be128 (ea+ pb 64))))
              (cv (with-ar 1 (mem 32 (ea+ pb 12)))))
          (declare (type u128 h tag j0) (type u32 cv))
          (with-ar 1 (probe-store pb 80))
          (when (= hs 0) (setq h (bswap 128 (enc 0))))
          ;; the additional data, their last block with zeros after it
          (loop while (and (> room 0) (or (>= an 16) (and (= laad 1) (> an 0)))) do
            (let ((c (min an 16)))
              (declare (type u64 c))
              (setq tag (gcm-mul (logxor tag (with-ar r3 (pad-block a3 c))) h))
              (step+ a3 c) (setq an (- an c) room (- room 16))))
          (cond ((and (= laad 0) (< an 16)) (setq cc 2))
                ((> an 0) (setq cc 3))
                (t
                 (with-ar r2 (probe-fetch a2 (min n room))) (with-ar r1 (probe-store a1 (min n room)))
                 (loop while (and (> room 0) (or (>= n 16) (and (= lpc 1) (> n 0)))) do
                   (let* ((c (min n 16)) (x (with-ar r2 (pad-block a2 c))) (y 0)
                          (keep (wrap 128 (ash (low-ones (* 8 c)) (- 128 (* 8 c))))))
                     (declare (type u64 c) (type u128 x y keep))
                     (setq cv (wrap 32 (+ cv 1)))
                     (setq y (logand keep (logxor x (bswap 128 (enc (bswap 128 (logior (wrap 128 (ash (ash j0 -32) 32)) cv)))))))
                     (setq tag (gcm-mul (logxor tag (if (= m 0) y x)) h))
                     (with-ar r1
                       (if (= c 16)
                           (set-be128 a1 y)
                           (dotimes (j c) (set-mem 8 (ea+ a1 j) (wrap 8 (ash y (* -8 (- 15 j))))))))
                     (step+ a1 c) (step+ a2 c) (setq n (- n c) room (- room 16))))
                 (cond ((and (= lpc 0) (< n 16)) (setq cc 2))
                       ((> n 0) (setq cc 3))
                       ;; the lengths, and the tag enciphered with the initial counter
                       (t (setq tag (logxor (gcm-mul (logxor tag (with-ar 1 (be128 (ea+ pb 48)))) h)
                                            (bswap 128 (enc (bswap 128 j0)))))))))
          (with-ar 1
            (when (= hs 0) (set-be128 (ea+ pb 32) h))
            (set-be128 (ea+ pb 16) tag) (set-mem 32 (ea+ pb 12) cv))))
      (when (= hs 0) (set-g32 0 (logior (g32 0) #x400)))
      (set-la r1 a1) (set-la r2 a2) (set-la r3 a3) (set-len (odd r2) n) (set-len (odd r3) an)
      (set-cc (wrap 2 cc)))))

;; the last block of CMAC (18-20) and the first tweak of XTS (50, 52)
(defs390 pcc (:since :zarch) (:doc "Perform Cryptographic Computation")
  (when (= (bit-at (g32 0) 7) 1) (raise :specification))
  (with-function (18 19 20 50 52)
    (with-ar 1
      (if (< fc 50)
          ;; the message's bits at 0, the message at 8, the chaining value at 24, the key at 40
          (let ((ml (mem 8 pb)))
            (declare (type u8 ml))
            (if (> ml 128)
                (set-cc 2)
                (with-aes-key (40)
                  (let* ((msg (be128 (ea+ pb 8))) (l (bswap 128 (enc 0))) (kx (xts-double l)) (ky (xts-double kx))
                         ;; ML bits of the message, a one, zeros
                         (x (if (= ml 128)
                                (logxor msg kx)
                                (logxor ky (logand msg (wrap 128 (ash (low-ones ml) (- 128 ml))))
                                        (wrap 128 (ash 1 (- 127 ml)))))))
                    (declare (type u128 msg l kx ky x))
                    (set-le128 (ea+ pb 24) (enc (logxor (bswap 128 x) (le128 (ea+ pb 24)))))
                    (set-cc 0)))))
          ;; the key, the tweak, the block's number J, the next bit of J, the parameter
          (with-aes-key (0)
            (a64 ((at2 (ea+ pb kb)))
              (let* ((j (be128 (ea+ at2 16))) (bit (be128 (ea+ at2 32))))
                (declare (type u128 j bit))
                (cond ((= j 0) (set-le128 (ea+ at2 48) (enc (le128 at2))) (set-cc 0))
                      ((> bit 127) (set-cc 2))
                      (t
                       ;; the partial result after the bits before BIT is the tweak times two to their number: this model
                       ;; always does all of J, so only a program's own BIT comes here not zero
                       (let ((p (if (= bit 0) (enc (le128 at2)) (le128 (ea+ at2 48)))) (sq 0))
                         (declare (type u128 p sq))
                         (dotimes (i 128)
                           (when (and (>= i bit) (= (bit-at j (- 127 i)) 1))
                             ;; two to the power 2^(127-I), by squaring
                             (setq sq 2)
                             (dotimes (q (- 127 i)) (setq sq (xts-mul sq sq)))
                             (setq p (xts-mul p sq))))
                         (probe-store (ea+ at2 32) 32)
                         (set-le128 (ea+ at2 48) p) (set-be128 (ea+ at2 32) 128) (set-cc 0)))))))))))

(defs390 pckmo (:since :zarch) (:doc "Perform Cryptographic Key Management Operation")
  (privileged)
  (when (= (bit-at (g32 0) 7) 1) (raise :specification))
  (with-function () nil))
(defs390 kdsa (:since :zarch) (:doc "Compute Digital Signature Authentication")
  (cpacf-reg r2) (with-function () nil))
(defs390 ppno (:since :zarch) (:doc "Perform Random Number Operation")
  (cpacf-reg r1) (cpacf-reg r2) (with-function () nil))

;;; ---- Message digests --------------------------------------------------------

(defmacro with-digest (&body body)
  "the chaining value of the function FC (1 SHA-1, 2 SHA-256, 3 SHA-512) in the array H, a block's words in W; (BLOCK)
   digests W and (SAVE) stores H"
  `(let ((h (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
         (w (make-array 80 :element-type '(unsigned-byte 64) :initial-element 0)))
     (with-ar 1
       (dotimes (i (if (= fc 1) 5 8)) (setf (aref h i) (if (= fc 3) (mem 64 (ea+ pb (* 8 i))) (mem 32 (ea+ pb (* 4 i)))))))
     (macrolet ((digest () '(case fc (1 (sha1-digest h w)) (2 (sha256-digest h w)) (t (sha512-digest h w))))
                (save () '(with-ar 1
                            (dotimes (i (if (= fc 1) 5 8))
                              (if (= fc 3) (set-mem 64 (ea+ pb (* 8 i)) (aref h i)) (set-mem 32 (ea+ pb (* 4 i)) (wrap 32 (aref h i))))))))
       ,@body)))
(defmacro digest-blocks (a count)
  "COUNT whole blocks from the address A, which steps on"
  `(dotimes (b ,count)
     (dotimes (i 16)
       (if (= fc 3)
           (progn (setf (aref w i) (with-ar r2 (mem 64 ,a))) (step+ ,a 8))
           (progn (setf (aref w i) (with-ar r2 (mem 32 ,a))) (step+ ,a 4))))
     (digest)))

(defs390 kimd (:since :zarch) (:doc "Compute Intermediate Message Digest")
  (cpacf-reg r2)
  (when (= (bit-at (g32 0) 7) 1) (raise :specification))
  (with-function (1 2 3 65)
    (a64 ((n (len-of (odd r2))) (a2 (la-of r2)) (todo (min n +unit+)) (size (case fc (3 128) (65 16) (t 64))))
      (when (/= (rem n size) 0) (raise :specification))
      (when (> n 0)
        (with-ar r2 (probe-fetch a2 todo)) (with-ar 1 (probe-store pb (case fc (1 20) (2 32) (3 64) (t 16))))
        (if (= fc 65)
            (let ((y (with-ar 1 (be128 pb))) (hk (with-ar 1 (be128 (ea+ pb 16)))))
              (declare (type u128 y hk))
              (dotimes (k (ash todo -4)) (setq y (gcm-mul (logxor y (with-ar r2 (be128 a2))) hk)) (step+ a2 16))
              (with-ar 1 (set-be128 pb y)))
            (with-digest (digest-blocks a2 (floor todo size)) (save)))
        (set-la r2 a2) (set-len (odd r2) (- n todo)))
      (set-cc (if (= n todo) 0 3)))))

;; the message's length in bits is in the parameter block after the chaining value; the padding is [FIPS180] 5.1
(defs390 klmd (:since :zarch) (:doc "Compute Last Message Digest")
  (cpacf-reg r2)
  (when (= (bit-at (g32 0) 7) 1) (raise :specification))
  (with-function (1 2 3)
    (a64 ((n (len-of (odd r2))) (a2 (la-of r2)) (size (if (= fc 3) 128 64)) (whole (min (* size (floor n size)) +unit+))
          (left (- n whole)))
      (with-ar r2 (probe-fetch a2 (min n +unit+))) (with-ar 1 (probe-store pb (case fc (1 20) (2 32) (t 64))))
      (with-digest
        (digest-blocks a2 (floor whole size))
        (when (< left size)
          (let* ((unit (if (= fc 3) 8 4)) (mb (* 2 unit)) (blocks (if (> (+ left 1 mb) size) 2 1)) (end (- (* blocks size) mb))
                 (ml-at (case fc (1 20) (2 32) (t 64))))
            (declare (type u64 unit mb blocks end ml-at))
            (dotimes (b blocks)
              (dotimes (i 16)
                (let ((x 0))
                  (declare (type u64 x))
                  (dotimes (j unit)
                    (let ((at (+ (* size b) (* unit i) j)))
                      (declare (type u64 at))
                      (setq x (logior (wrap 64 (ash x 8))
                                      (cond ((< at left) (with-ar r2 (mem 8 (ea+ a2 at)))) ((= at left) #x80) ((< at end) 0)
                                            (t (with-ar 1 (mem 8 (ea+ pb (+ ml-at (- at end)))))))))))
                  (setf (aref w i) x)))
              (digest)))
          (step+ a2 left) (setq left 0))
        (save))
      (when (> n 0) (set-la r2 a2) (set-len (odd r2) left))
      (set-cc (if (= left 0) 0 3)))))
