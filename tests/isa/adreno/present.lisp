;;;; present.lisp - the raw present writer (src/isa/adreno/present.lisp) against turnip's own streams on the phones.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The reference is Mesa's turnip: vkCmdCopyBufferToImage of a 256 x 64 RGBA8 buffer into a UBWC image, captured with
;;;; FD_RD_DUMP=full and decoded by Mesa's cffdump (tests/isa/adreno/bringup), on the POCO F8 Pro's a830 and the Poco
;;;; M3's a610. The writer, given a capture's addresses (the image: its flag plane, the colour plane 4096 bytes on;
;;;; the buffer, 1024 bytes a row; the a610's scratch dword), must write the same dwords: the init's opening and its
;;;; CCU word, the copy between the caches' blocks word for word. A linear destination takes the same copy with the
;;;; linear tile mode and no flag plane.

(in-package :isa.adreno)

(setq *kmd-trace* nil)
(defvar *k* (make-kmd))
(setf (aref (kmd-map *k*) 0) (host-adreno-map 0 0 16384))

(defun words (from to)
  (loop for i from from below to collect (host-adreno-map-read32 (aref (kmd-map *k*) 0) (* 4 i))))

(defun same (what got want)
  (if (equal got want)
      (format t "~A: ~D dwords, turnip's~%" what (length got))
      (format t "~A: MISMATCH~%  ours   ~{~8,'0X~^ ~}~%  turnip ~{~8,'0X~^ ~}~%" what got want)))

;; each chip's capture: its init's opening (and CCU word), its caches' block, its copy, the addresses it used
(defparameter *ref*
  (if (= (adreno-chip) 6)
      (list :base #x500000000 :scratch #x500034000
            :init '(#x70460001 #x00000031 #x40bb0801 #x000fffff #x70268000 #x408e0701 #x01000001)
            :caches '(#x70460004 #x0000001d #x00034000 #x00000005 #x00000000 #x70460004 #x0000001c #x00034000
                      #x00000005 #x00000000 #x70460001 #x00000019 #x70460001 #x00000018 #x70460004 #x00000004
                      #x00034000 #x00000005 #x00000000 #x70460001 #x00000031 #x40bb0801 #x0007fe00 #x48a9c001
                      #x00000001 #x48ab0801 #x00000001 #x70928000 #x70268000)
            :copy '(#x488c0101 #x00000000 #x408c0001 #x00f03000 #x48840001 #x00f03000 #x48acc001 #x0000f180
                    #x408c1704 #x00001330 #x00057000 #x00000005 #x00000010 #x488c2083 #x00056000 #x00000005
                    #x00004001 #x48b4c085 #x00500030 #x00200100 #x00078000 #x00000005 #x00002000 #x48840502
                    #x00000000 #x003f00ff #x40840104 #x00000000 #x0000ff00 #x00000000 #x00003f00 #x702c0001
                    #x00000003)
            :dest 37)
      (list :base #x4000000000 :scratch 0
            :init '(#x70970001 #x00000003 #x70460001 #x00000019 #x70460001 #x00000018 #x70460001 #x00000028
                    #x70460001 #x00000033 #x70268000 #x48ab1f01 #x0000003f #x70268000 #x4088e501 #x087009f0)
            :caches '(#x70460001 #x00000021 #x70460001 #x00000020 #x70460001 #x00000019 #x70460001 #x00000018
                      #x70460001 #x00000031 #x70460001 #x00000033 #x48a9c001 #x00000001 #x48ab0801 #x00000001
                      #x70928000 #x70268000 #x70138000)
            :copy '(#x488c0101 #x00000000 #x408c0001 #x00f03000 #x40850001 #x00f03000 #x48b2d201 #x20000000
                    #x40a9bf01 #x0000f180 #x408c1704 #x00001330 #x00057000 #x00000040 #x00000010 #x488c2083
                    #x00056000 #x00000040 #x00004001 #x48b2d201 #xa0000000 #x48b2c085 #x00500030 #x00200100
                    #x00078000 #x00000040 #x00002000 #x40850502 #x00000000 #x003f00ff #x48850104 #x00000000
                    #x0000ff00 #x00000000 #x00003f00 #x702c0001 #x00000003)
            :dest 29)))

(let* ((r *ref*) (base (getf r :base)) (scratch (getf r :scratch)) (n (adreno-present-init *k* scratch)))
  (same "init" (words 0 n) (getf r :init))
  (let ((end (adreno-present-copy *k* 0 scratch (+ base #x78000) 1024 256 64 (+ base #x56000) 1024 +apr-ubwc+ 64 4096)))
    (same "copy into UBWC" (words 0 end) (append (getf r :caches) (getf r :copy) (getf r :caches))))
  ;; a linear destination: the tile mode linear, no FLAGS, no flag plane's packet, the colour at its start
  (let ((end (adreno-present-copy *k* 0 scratch (+ base #x78000) 1024 256 64 (+ base #x90000) 1024 +apr-linear+ 0 0)))
    (format t "copy into linear: ~D dwords, the destination ~{~8,'0X~^ ~}~%" end
            (words (getf r :dest) (+ (getf r :dest) 5))))
  ;; ARGB guest source into UBWC: identical length to copy into UBWC, differing only in TPL1_A2D_SRC_TEXTURE_INFO swap (ZYXW)
  (let* ((ref-end (adreno-present-copy *k* 0 scratch (+ base #x78000) 1024 256 64 (+ base #x56000) 1024 +apr-ubwc+ 64 4096))
         (ref-w (words 0 ref-end))
         (argb-end (adreno-present-copy-argb *k* 0 scratch (+ base #x78000) 1024 256 64 (+ base #x56000) 1024 +apr-ubwc+ 64 4096))
         (argb-w (words 0 argb-end))
         (diffs (loop for i from 0 below (min ref-end argb-end)
                      for a in ref-w for b in argb-w
                      unless (= a b) collect (list i a b))))
    (format t "copy argb into UBWC: ~D dwords, ~D diff~:[s~;~]:~{ [~D] ~8,'0X->~8,'0X~}~%"
            argb-end (length diffs) (= (length diffs) 1) (apply #'append diffs))))
;; a frame's pitch the chip's source pitch cannot hold (an a6xx's counts 64 bytes): refused, said, on the a6xx
(format t "copy from a 68-byte pitch: ~D~%"
        (adreno-present-copy *k* 0 (getf *ref* :scratch) #x500078000 68 17 5 #x500090000 128 +apr-linear+ 0 0))
