;;;; present.lisp - the raw present writer (src/isa/adreno/present.lisp) against turnip's own stream on the a830.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The reference is Mesa's turnip on the POCO F8 Pro: vkCmdCopyBufferToImage of a 256 x 64 RGBA8 buffer into a
;;;; UBWC image, captured with FD_RD_DUMP=full and decoded by Mesa's cffdump (notas: xspe-ubwc, tucap-decode-a830).
;;;; The writer, given the capture's addresses (the image at 4000056000: its flag plane, the colour plane 4096 bytes
;;;; on; the buffer at 4000078000, 1024 bytes a row), must write the same dwords: the init's opening (thread control,
;;;; the invalidates, SP_UPDATE_CNTL) and its CCU word, the copy between the caches' cleans word for word. A linear
;;;; destination takes the same copy with the linear tile mode and no flag plane. On a chip the writer does not
;;;; describe (the a610's a6xx) the init is refused, said.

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

(if (/= (adreno-chip) 8)
    (format t "init: ~D dwords~%" (adreno-present-init *k*))
    (let ((n (adreno-present-init *k*)))
      ;; turnip's opening of the context, then its RB_CCU_CACHE_CNTL write
      (same "init" (words 0 n)
            '(#x70970001 #x00000003 #x70460001 #x00000019 #x70460001 #x00000018 #x70460001 #x00000028 #x70460001
              #x00000033 #x70268000 #x48ab1f01 #x0000003f #x70268000 #x4088e501 #x087009f0))
      ;; turnip's copy into the UBWC image, with the caches' block before it and the same block after it
      (let* ((caches '(#x70460001 #x00000021 #x70460001 #x00000020 #x70460001 #x00000019 #x70460001 #x00000018
                       #x70460001 #x00000031 #x70460001 #x00000033 #x48a9c001 #x00000001 #x48ab0801 #x00000001
                       #x70928000 #x70268000 #x70138000))
             (copy '(#x488c0101 #x00000000 #x408c0001 #x00f03000 #x40850001 #x00f03000 #x48b2d201 #x20000000
                     #x40a9bf01 #x0000f180 #x408c1704 #x00001330 #x00057000 #x00000040 #x00000010 #x488c2083
                     #x00056000 #x00000040 #x00004001 #x48b2d201 #xa0000000 #x48b2c085 #x00500030 #x00200100
                     #x00078000 #x00000040 #x00002000 #x40850502 #x00000000 #x003f00ff #x48850104 #x00000000
                     #x0000ff00 #x00000000 #x00003f00 #x702c0001 #x00000003))
             (end (adreno-present-copy *k* 0 #x4000078000 1024 256 64 #x4000056000 1024 +apr-ubwc+ 64 4096)))
        (same "copy into UBWC" (words 0 end) (append caches copy caches)))
      ;; a linear destination: the tile mode linear, no FLAGS, no flag plane's packet, the colour at its start
      (let ((end (adreno-present-copy *k* 0 #x4000078000 1024 256 64 #x4000090000 1024 +apr-linear+ 0 0)))
        (format t "copy into linear: ~D dwords, the destination ~{~8,'0X~^ ~}~%" end (words 29 34)))))
