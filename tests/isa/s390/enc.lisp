;;;; enc.lisp - S/390 and z/Architecture encoding/decoding tests against gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want)))

;; 1. Verify every canonical encoding in zarch (2B, 4B, 6B) encodes and decodes back to itself
(let ((cnt16 0) (cnt32 0) (cnt48 0))
  (dolist (e (s390-encodings :zarch))
    (let* ((name (first e))
           (len (third e))
           (isa (s390-model-isa :zarch len))
           (i (find-insn isa name))
           (word (s390-encode name))
           (idx (ecase len
                  (2 (incf cnt16) (zarch-decode16 word))
                  (4 (incf cnt32) (zarch-decode32 word))
                  (6 (incf cnt48) (zarch-decode48 word)))))
      (check name idx (insn-index i))))
  (format t "zarch round-trip: ~D (2B) + ~D (4B) + ~D (6B) = ~D ok~%"
          cnt16 cnt32 cnt48 (+ cnt16 cnt32 cnt48)))

;; 2. Verify ESA/390 G5 encodings round-trip in esa390
(let ((cnt 0))
  (dolist (e (s390-encodings :esa390))
    (let* ((name (first e))
           (len (third e))
           (isa (s390-model-isa :esa390 len))
           (i (find-insn isa name))
           (word (s390-encode name))
           (idx (ecase len
                  (2 (esa390-decode16 word))
                  (4 (esa390-decode32 word))
                  (6 (esa390-decode48 word)))))
      (check (list :esa390 name) idx (insn-index i))
      (incf cnt)))
  (format t "esa390 round-trip: ~D ok~%" cnt))

;; 3. Verify known architectural machine words (big-endian) against Principles of Operation
(check 'ar-bytes   (s390-encode 'ar :r1 1 :r2 2) #x1A12)
(check 'lr-bytes   (s390-encode 'lr :r1 3 :r2 4) #x1834)
(check 'bcr-br     (s390-encode 'bcr :m1 15 :r2 14) #x07FE)
(check 'l-bytes    (s390-encode 'l :r1 1 :x2 0 :b1 2 :d1 4) #x58102004)
(check 'ahi-bytes  (s390-encode 'ahi :r1 1 :i2 5) #xA71A0005)
(check 'mvc-bytes  (s390-encode 'mvc :l 3 :b1 1 :d1 0 :b2 2 :d2 0) #xD20310002000)
(check 'lg-bytes   (s390-encode 'lg :r1 1 :x2 0 :b1 2 :dl 8 :dh 0) #xE31020080004)
(check 'lg-neg     (s390-encode 'lg :r1 1 :x2 0 :b1 2 :dl #xFF8 :dh #xFF) #xE3102FF8FF04)
(check 'larl-bytes (s390-encode 'larl :r1 1 :ri 4) #xC01000000004)
(check 'agr-bytes  (s390-encode 'agr :r1 5 :r2 6) #xB9080056)
(check 'ark-bytes  (s390-encode 'ark :r1 1 :r2 2 :r3 3) #xB9F83012)
(check 'enc-fn-ar  (s390-enc/ar 1 2) #x1A12)
(check 'enc-fn-lg  (s390-enc/lg 1 0 2 8 0) #xE31020080004)

;; 4. Illegal opcode returns -1
(check 'illegal16 (zarch-decode16 #x0000) -1)
(format t "PASS s390_enc~%")
