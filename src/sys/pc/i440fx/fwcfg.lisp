;;;; fwcfg.lisp - PC fw_cfg device at 510h-511h / 514h-51Bh and firmware configuration items.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ports and item keys per [QEMU-FWCFG] and [QEMU-PC] *(unverified)*.

(in-package :sys.pc)

(declaim (type fwcfg *fwcfg*))
(defparameter *fwcfg* (make-fwcfg))

(defdevice fwcfg-ports :size #x10 :width 32 :ports t)
(defdevreg fwcfg-ports selector 0 :sizes (2 4) :access :wo :keep 0
  :write ((fwcfg-select *fwcfg* (logand v #xFFFF))))
(defdevreg fwcfg-ports data 1 :access :ro :read (fwcfg-data-read *fwcfg*) :read-acts t)
(defdevreg fwcfg-ports dma-high 4 :sizes (4) :keep 0
  :read (fwcfg-dma-read *fwcfg* 0) :write ((fwcfg-dma-write *fwcfg* 0 v)))
(defdevreg fwcfg-ports dma-low 8 :sizes (4) :keep 0
  :read (fwcfg-dma-read *fwcfg* 1) :write ((fwcfg-dma-write *fwcfg* 1 v) (map-changed)))
(define-device-access fwcfg-ports :read fwcfg-port-read :write fwcfg-port-write)

(defmacro stage-string (s)
  (let ((ea (gensym "EA")))
    `(let ((,ea (stage-alloc ,(+ 1 (length s)))))
       (declare (type u32 ,ea))
       ,@(loop for c across s for k from 0 collect `(mem-write 8 (+ ,ea ,k) ,(char-code c)))
       (mem-write 8 (+ ,ea ,(length s)) 0)
       ,ea)))

(defun fw-item (key size v)
  (declare (type u32 key size) (type u64 v))
  (let ((ea (stage-alloc size)))
    (declare (type u32 ea))
    (dotimes (k size) (mem-write 8 (+ ea k) (ldb (byte 8 (* 8 k)) v)))
    (fwcfg-add *fwcfg* key ea size))
  nil)

(defun fwcfg-items ()
  "Populate fw_cfg items in the staging area after RAM split."
  (fwcfg-clear *fwcfg*)
  (fwcfg-reset *fwcfg*)
  (fwcfg-set-wide-memory *fwcfg* (ram-end))
  (let ((sig (stage-string "QEMU")))
    (declare (type u32 sig))
    (fwcfg-add *fwcfg* 0 sig 4))
  (fw-item 1 4 3)                       ; ID: traditional + DMA
  (let ((uuid (stage-alloc 16)))
    (declare (type u32 uuid))
    (dotimes (k 16) (mem-write 8 (+ uuid k) 0))
    (fwcfg-add *fwcfg* 2 uuid 16))
  (fw-item 3 8 *ram-size*)
  (fw-item 4 2 0)                       ; nographic
  (fw-item 5 2 1)                       ; CPUs
  (fw-item #xE 2 0)                     ; boot menu
  (fw-item #xF 2 1)                     ; max CPUs
  (fw-item #x8002 4 1)                  ; IRQ0 override
  (let ((e (stage-alloc 40)) (n (if (> *ram-high* #x100000000) 2 1)))
    (declare (type u32 e n))
    (mem-write 64 e 0 :le)
    (mem-write 64 (+ e 8) *ram-top* :le)
    (mem-write 32 (+ e 16) 1 :le)
    (mem-write 64 (+ e 20) #x100000000 :le)
    (mem-write 64 (+ e 28) (- *ram-high* #x100000000) :le)
    (mem-write 32 (+ e 36) 1 :le)
    (fwcfg-add-file *fwcfg* (stage-string "etc/e820") e (* 20 n)))
  nil)
