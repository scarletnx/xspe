;;;; putllc_moved.lisp - MFC PUTLLC calls mfc-moved on a successful conditional store and skips it on failure.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.spu)

(defvar *moved* nil)

(defun mfc-moved (get ea size)
  (declare (type (unsigned-byte 32) ea size))
  (push (list get ea size) *moved*)
  nil)

(defun putllc-moved-check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;; 1. Successful PUTLLC notifies mfc-moved with (nil aligned-line 128)
(mem-write 32 #x60000 #x11223344)
(let ((cpu (make-spu)))
  (spu-chan-write cpu +mfc-lsa+ #x4000)
  (spu-chan-write cpu +mfc-eal+ #x60000)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (let ((st-get (spu-rdch cpu +mfc-rdatomicstat+)))
    (ls-write 32 #x4000 #x12345678)
    (setq *moved* nil)
    (spu-chan-write cpu +mfc-eal+ #x60040)
    (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
    (let ((st-put (spu-rdch cpu +mfc-rdatomicstat+)))
      (putllc-moved-check "successful putllc calls mfc-moved with aligned line"
                          (list st-get st-put (mem-read 32 #x60000) (reverse *moved*))
                          (list +mfc-getllar-success+ +mfc-putllc-success+ #x12345678 '((nil #x60000 128)))))))

;; 2. Failed PUTLLC after external store does not call mfc-moved
(mem-write 32 #x60100 #xAABBCCDD)
(let ((cpu (make-spu)))
  (spu-chan-write cpu +mfc-lsa+ #x4100)
  (spu-chan-write cpu +mfc-eal+ #x60100)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (spu-rdch cpu +mfc-rdatomicstat+)
  (mem-write 32 #x60100 #xDEADBEEF)
  (ls-write 32 #x4100 #xCAFEBABE)
  (setq *moved* nil)
  (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
  (let ((st-put (spu-rdch cpu +mfc-rdatomicstat+)))
    (putllc-moved-check "failed putllc after lost reservation skips mfc-moved"
                        (list st-put (mem-read 32 #x60100) *moved*)
                        (list +mfc-putllc-failure+ #xDEADBEEF nil))))

;; 3. Failed PUTLLC without reservation does not call mfc-moved
(let ((cpu (make-spu)))
  (spu-chan-write cpu +mfc-lsa+ #x4200)
  (spu-chan-write cpu +mfc-eal+ #x60200)
  (setq *moved* nil)
  (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
  (let ((st-put (spu-rdch cpu +mfc-rdatomicstat+)))
    (putllc-moved-check "putllc without reservation skips mfc-moved"
                        (list st-put *moved*)
                        (list +mfc-putllc-failure+ nil))))

;; 4. Failed PUTLLC with mismatched EA does not call mfc-moved
(let ((cpu (make-spu)))
  (spu-chan-write cpu +mfc-lsa+ #x4200)
  (spu-chan-write cpu +mfc-eal+ #x60200)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (spu-rdch cpu +mfc-rdatomicstat+)
  (setq *moved* nil)
  (spu-chan-write cpu +mfc-eal+ #x60280)
  (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
  (let ((st-put (spu-rdch cpu +mfc-rdatomicstat+)))
    (putllc-moved-check "putllc with mismatched EA skips mfc-moved"
                        (list st-put *moved*)
                        (list +mfc-putllc-failure+ nil))))

;; 5. PUTLLUC notifies mfc-moved with the same (nil aligned-line 128) shape
(let ((cpu (make-spu)))
  (ls-write 32 #x4300 #x55667788)
  (spu-chan-write cpu +mfc-lsa+ #x4300)
  (spu-chan-write cpu +mfc-eal+ #x60320)
  (setq *moved* nil)
  (spu-chan-write cpu +mfc-cmd+ +mfc-putlluc+)
  (let ((st-uc (spu-rdch cpu +mfc-rdatomicstat+)))
    (putllc-moved-check "putlluc matches mfc-moved notification shape"
                        (list st-uc (mem-read 32 #x60300) (reverse *moved*))
                        (list +mfc-putlluc-success+ #x55667788 '((nil #x60300 128))))))
