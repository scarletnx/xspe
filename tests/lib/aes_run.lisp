;;;; aes_run.lisp - AES and its modes (core/crypto/aes-modes.lisp, aes-gcm.lisp) on this machine's CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Compiled as a kit compiles them, with the steps that the build found for its host. All with keys of 128 and of 256 bits:
;;;;  - CTR and GCM of each length from 0 to 300, ECB and CBC of 0 to 40 blocks, XTS of 1 to 40 with the sector's number in both
;;;;    byte orders, at changing addresses, and GCM of 2 MiB and 13 bytes: the SHA-256 of all answers, as plain Python
;;;;    gives them ([FIPS197], [SP800-38A], [IEEE1619], [SP800-38D], itself checked with their vectors; lib_cipher has those)
;;;;  - GCM's test cases 1 to 5 and 14 to 16 of its designers (McGrew and Viega, appendix B)
;;;;  - counters that carry out of 32 bits, out of 64 and out of all 128, and the state that is left for the next call; GCM's, that
;;;;    turns over within its 32 bits, by an IV solved for that
;;;;  - GCM decrypted again, and refused, with the data zeroed, for one wrong bit in the data, the additional data and the tag
;;;;  - each kernel against its own text: random keys of 10, 12 and 14 rounds, random blocks and states, each address modulo 16

(in-package :lib)

(declaim (type (simple-array u32 (60)) *run-rk*) (type (simple-array (unsigned-byte 8) (16)) *run-iv* *run-iv2* *run-y* *run-y2*))
(defparameter *run-rk* (make-array 60 :element-type 'u32 :initial-element 0))
(defparameter *run-iv* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *run-iv2* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *run-y* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *run-y2* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun run-iv (n)
  "*AES-IV* for case N: its last 0, 4, 8 or 16 bytes all 1 but for the lowest bits, so that the counter carries out of them"
  (declare (type u32 n))
  (let* ((k (logand n 3)) (w (cond ((= k 0) 0) ((= k 1) 4) ((= k 2) 8) (t 16))))
    (declare (type u32 k w))
    (dotimes (i 16)
      (setf (aref *aes-iv* i) (if (>= i (- 16 w)) (if (= i 15) (- 255 (logand (ash n -2) 15)) 255)
                                  (logand (+ (* i 73) (logand (* 7 n) #xFF)) #xFF)))))
  nil)

(defun run-put (to ea n)
  "the N bytes at EA to TO -> what is behind them"
  (declare (type u32 to ea n))
  (host-mem-move to ea n)
  (wrap 32 (+ to n)))
(defun run-put-iv (to)
  (declare (type u32 to))
  (dotimes (i 16) (mem-write 8 (+ to i) (aref *aes-iv* i)))
  (wrap 32 (+ to 16)))

(defmacro run-all ((to all out hex) &body body)
  "whether all that BODY writes at TO, from ALL on, has the SHA-256 HEX"
  `(let ((,to ,all))
     (declare (type u32 ,to))
     ,@body
     (sha256-message ,all (- ,to ,all) ,out)
     (digest-is ,out ,hex)))

(defmacro ctr-lengths (buf all out hex)
  `(run-all (to ,all ,out ,hex)
     (dotimes (n 301)
       (let ((ea (+ ,buf (mod n 17))))
         (declare (type u32 ea))
         (run-iv n)
         (run-fill ea n (logand n #xFF))
         (aes-ctr ea n)
         (setq to (run-put-iv (run-put to ea n)))))))

(defmacro cbc-ecb-lengths (buf all out hex)
  `(run-all (to ,all ,out ,hex)
     (dotimes (b 41)
       (let ((ea (+ ,buf (mod b 17))) (n (* 16 b)))
         (declare (type u32 ea n))
         ,@(loop for (f iv) in '((aes-cbc-encrypt t) (aes-cbc-decrypt t) (aes-ecb-encrypt nil) (aes-ecb-decrypt nil))
                 collect `(progn (run-iv b) (run-fill ea n b) (,f ea n) (setq to (run-put to ea n))
                                 ,@(when iv '((setq to (run-put-iv to))))))))))

(defmacro xts-lengths (bits key buf all out hex)
  `(run-all (to ,all ,out ,hex)
     (dotimes (b 41)
       (when (> b 0)
         (let ((ea (+ ,buf (mod b 17))) (n (* 16 b)) (sector (+ #x0123456700000000 (* (the u64 b) #x10203))))
           (declare (type u32 ea n) (type u64 sector))
           (dotimes (way 2)
             (run-fill ea n b)
             (aes-xts-bits ,key ,bits ea n sector n way way)
             (setq to (run-put to ea n))))))))

(defmacro gcm-lengths (iv aad tag buf all out hex)
  `(run-all (to ,all ,out ,hex)
     (dotimes (n 301)
       (let ((ea (+ ,buf (mod n 17))) (ivn (if (= (mod n 3) 0) (+ 1 (mod n 50)) 12)) (an (mod n 37)))
         (declare (type u32 ea ivn an))
         (run-fill ,iv ivn (logand (* 11 n) #xFF)) (run-fill ,aad an (logand n #xFF)) (run-fill ea n (logand n #xFF))
         (aes-gcm-encrypt ,iv ivn ,aad an ea n ,tag)
         (setq to (run-put (run-put to ea n) ,tag 16))))))

(defun gcm-back (iv aad tag buf)
  "1 when what was encrypted is decrypted again, and refused and zeroed after one bit of it, of the tag or of AAD has changed"
  (declare (type u32 iv aad tag buf))
  (let ((ok 1) (n 217))
    (declare (type u32 ok n))
    (dotimes (way 4)
      (run-fill iv 12 way) (run-fill aad 20 way) (run-fill buf n way)
      (aes-gcm-encrypt iv 12 aad 20 buf n tag)
      (let ((at (cond ((= way 1) (+ buf 216)) ((= way 2) (+ tag 15)) (t (+ aad 19)))))
        (declare (type u32 at))
        (when (> way 0) (mem-write 8 at (logxor (mem-read 8 at) 16))))
      (when (/= (aes-gcm-decrypt iv 12 aad 20 buf n tag) (if (= way 0) 1 0)) (setq ok 0))
      (dotimes (i n)
        (when (/= (mem-read 8 (+ buf i)) (if (= way 0) (logand (* i 73) #xFF) 0)) (setq ok 0))))
    ok))

;; GCM's published cases: the key's bits, the key, the IV, the additional data, the text, its encryption, the tag
(defmacro gcm-case ((key iv aad tag buf) bits k n a p c m)
  (flet ((bytes (hex) (floor (length hex) 2)))
    `(progn
       (hex-at ,key ,k) (hex-at ,iv ,n) (hex-at ,aad ,a) (hex-at ,buf ,p)
       (aes-set-key ,key ,bits)
       (aes-gcm-encrypt ,iv ,(bytes n) ,aad ,(bytes a) ,buf ,(bytes p) ,tag)
       (and (digest-is ,buf ,c) (digest-is ,tag ,m)
            (= (aes-gcm-decrypt ,iv ,(bytes n) ,aad ,(bytes a) ,buf ,(bytes p) ,tag) 1)
            (digest-is ,buf ,p)))))
(defmacro gcm-cases (&rest places)
  (let* ((k "feffe9928665731c6d6a8f9467308308") (n "cafebabefacedbaddecaf888") (a "feedfacedeadbeeffeedfacedeadbeefabaddad2")
         (p (concatenate 'string "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72"
                         "1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255"))
         (c128 (concatenate 'string "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e"
                            "21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091473f5985"))
         (c256 (concatenate 'string "522dc1f099567d07f47f37a32a84427d643a8cdcbfe5c0c97598a2bd2555d1aa"
                            "8cb08e48590dbb3da7b08b1056828838c5f61e6393ba7a0abcc9f662898015ad"))
         (z (make-string 32 :initial-element #\0)) (zn (subseq z 0 24)) (z2 (concatenate 'string z z)) (k2 (concatenate 'string k k)))
    `(and ,@(loop for case in `((128 ,z ,zn "" "" "" "58e2fccefa7e3061367f1d57a4e7455a")
                                (128 ,z ,zn "" ,z "0388dace60b6a392f328c2b971b2fe78" "ab6e47d42cec13bdf53a67b21257bddf")
                                (128 ,k ,n "" ,p ,c128 "4d5c2af327cd64a62cf35abd2ba6fab4")
                                (128 ,k ,n ,a ,(subseq p 0 120) ,(subseq c128 0 120) "5bc94fbc3221a5db94fae95ae7121a47")
                                (128 ,k ,(subseq n 0 16) ,a ,(subseq p 0 120)
                                     ,(concatenate 'string "61353b4c2806934a777ff51fa22a4755699b2a714fcdc6f83766e5f97b6c7423"
                                                   "73806900e49f24b22b097544d4896b424989b5e1ebac0f07c23f4598")
                                     "3612d2e79e3b0785561be14aaca2fccb")
                                (256 ,z2 ,zn "" ,z "cea7403d4d606b6e074ec5d3baf39d18" "d0d1c8a799996bf0265b98b5d48ab919")
                                (256 ,k2 ,n "" ,p ,c256 "b094dac5d93471bdec1a502270e3cc6c")
                                (256 ,k2 ,n ,a ,(subseq p 0 120) ,(subseq c256 0 120) "76fc6ece0f4e1768cddf8853bb2d551b"))
                  collect `(gcm-case ,places ,@case)))))

(defun gcm-turn (iv tag buf all out)
  "300 bytes encrypted behind the IV at IV, 16 bytes, and their tag: the digest at OUT"
  (declare (type u32 iv tag buf all out))
  (run-fill buf 300 0)
  (aes-gcm-encrypt iv 16 iv 0 buf 300 tag)
  (sha256-message all (- (the u32 (run-put (run-put all buf 300) tag 16)) all) out)
  nil)

(defmacro aes-as-its-text (buf buf2 kernel &optional iv)
  "whether KERNEL and its text leave the same blocks, and the same IV and GHASH state"
  `(let ((ok 1))
     (declare (type u32 ok))
     (dotimes (c 60)
       (let ((ea (+ ,buf (logand c 15))) (eb (+ ,buf2 (logand c 15))) (n (mod c 23)) (nr (+ 10 (* 2 (mod c 3)))))
         (declare (type u32 ea eb n nr))
         (dotimes (i 60) (setf (aref *run-rk* i) (run-random)))
         (dotimes (i 16)
           (setf (aref *run-iv* i) (logand (run-random) #xFF) (aref *run-iv2* i) (aref *run-iv* i)
                 (aref *run-y* i) (logand (run-random) #xFF)))
         (when (= (logand c 1) 1)             ; a counter that carries, in GCM's kernels too
           (run-iv (ash c -1))
           (dotimes (i 16) (setf (aref *run-iv* i) (aref *aes-iv* i) (aref *run-iv2* i) (aref *aes-iv* i))))
         (dotimes (i (* 4 n)) (let ((x (run-random))) (declare (type u32 x)) (mem-write 32 (+ ea (* 4 i)) x) (mem-write 32 (+ eb (* 4 i)) x)))
         (dotimes (i 16) (setf (aref *ghash-state* i) (aref *run-y* i)))
         (,kernel *run-rk* nr ,@(when iv '(*run-iv*)) ea n)
         (dotimes (i 16) (setf (aref *run-y2* i) (aref *ghash-state* i) (aref *ghash-state* i) (aref *run-y* i)))
         (text-of ,kernel *run-rk* nr ,@(when iv '(*run-iv2*)) eb n)
         (dotimes (i 16)
           (when (or (/= (aref *run-iv* i) (aref *run-iv2* i)) (/= (aref *run-y2* i) (aref *ghash-state* i))) (setq ok 0)))
         (dotimes (i (* 4 n)) (when (/= (mem-read 32 (+ ea (* 4 i))) (mem-read 32 (+ eb (* 4 i)))) (setq ok 0)))))
     (= ok 1)))

(define-entry main "main" ()
  (stage-reset)
  (let ((buf (stage-alloc #x200100)) (all (stage-alloc 65536)) (out (stage-alloc 64)) (key (stage-alloc 64)) (iv (stage-alloc 64))
        (aad (stage-alloc 64)) (tag (stage-alloc 64)))
    (declare (type u32 buf all out key iv aad tag))
    (macrolet ((with-key (bits seed ctr cbc-ecb xts gcm)
                 `(progn
                    (run-fill key ,(floor bits 8) ,seed)
                    (aes-set-key key ,bits)
                    (run-check ,(format nil "aes-~D ctr, each length from 0 to 300" bits) (ctr-lengths buf all out ,ctr))
                    (run-check ,(format nil "aes-~D cbc and ecb, both ways, 0 to 40 blocks" bits) (cbc-ecb-lengths buf all out ,cbc-ecb))
                    (run-check ,(format nil "aes-~D gcm, each length from 0 to 300" bits) (gcm-lengths iv aad tag buf all out ,gcm))
                    (run-check ,(format nil "aes-~D gcm, decrypted again, and one bit wrong" bits) (= (gcm-back iv aad tag buf) 1))
                    (run-fill (+ key ,(floor bits 8)) ,(floor bits 8) 9)
                    (run-check ,(format nil "aes-~D xts, 1 to 40 blocks" bits) (xts-lengths ,bits key buf all out ,xts)))))
      (with-key 128 3 "af7b2b99ec4d6e5221bfed464ca52b35a3613f82ef1205c11c452a2d9774e812"
        "4c7e98959b65dca4825f2327bde56f02dcab772e0de1e6758e4bec3e1db7e11e"
        "7a1486e7e23a41d39e97182b8ef0f7562cb6fb27c6f165baf98a976322cba1ae"
        "c43fb9559431495667abaef3bdcc767611965eb573aebf8aba4adc8bba3cf1b7")
      (with-key 256 5 "28bbe6deb68b67d866a637dc24928dbca2f4c79f04849b2b86ceca7362da53ec"
        "d280f2956d4d8092fc5beb1966f382b04d5fa480fe30e0fe6edbd4b2bb54ef2b"
        "a89728e98f73bd0ae918754a6d13ae66dc86fa0a5794af8fd5b232a947273cde"
        "8b1ef20de3c2e8dca3172ca119df2fc0af9e70e67fc1dd8ce036b6ce8b2b0321"))
    (run-check "gcm's published cases" (gcm-cases key iv aad tag buf))
    (run-fill key 16 3) (aes-set-key key 128)
    (hex-at iv "6c62ef8c86b3d101c15b8fa4a77d7b9b")
    (run-check "aes-128 gcm, the counter turns over"
      (progn (gcm-turn iv tag buf all out) (digest-is out "32b9dee01e3fd1114cf0de65ef6da8e0c006f92d5f0c1c167904398b71db1c1e")))
    (run-fill iv 12 1) (run-fill aad 20 2) (run-fill buf #x20000D 42)
    (run-check "aes-128 gcm, 2 MiB and 13 bytes"
      (progn (aes-gcm-encrypt iv 12 aad 20 buf #x20000D tag)
             (dotimes (i 16) (mem-write 8 (+ buf #x20000D i) (mem-read 8 (+ tag i))))
             (sha256-message buf #x20001D out)
             (digest-is out "35993cfc5496fee2d701898fcc1f8e2505f30d6152cf70af8dab243bb720c55f")))
    (run-check "one block as its text"
      (progn (dotimes (i 60) (setf (aref *run-rk* i) (run-random)))
             (dotimes (i 16) (setf (aref *run-iv* i) (* 7 i) (aref *run-iv2* i) (* 7 i)))
             (aes-encrypt-block *run-rk* 10 *run-iv*)
             (text-of aes-encrypt-block *run-rk* 10 *run-iv2*)
             (let ((ok 1)) (declare (type u32 ok)) (dotimes (i 16) (when (/= (aref *run-iv* i) (aref *run-iv2* i)) (setq ok 0))) (= ok 1))))
    (macrolet ((each (&rest kernels)
                 `(progn ,@(loop for (k . more) in kernels
                                 collect `(run-check ,(format nil "~(~A~) as its text" k) (aes-as-its-text buf (+ buf 4096) ,k ,@more))))))
      (each (aes-encrypt-blocks) (aes-decrypt-blocks) (aes-cbc-encrypt-blocks t) (aes-cbc-decrypt-blocks t) (aes-ctr-blocks t)
            (aes-xts-encrypt-blocks t) (aes-xts-decrypt-blocks t) (aes-gcm-encrypt-blocks t) (aes-gcm-decrypt-blocks t))))
  (if (> *run-fails* 0) 1 0))
