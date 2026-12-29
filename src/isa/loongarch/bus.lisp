;;;; bus.lisp - the memory under the instructions in a system build: every MEM and SET-MEM translated and checked.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after mmu.lisp, before any DEFLA body expands, when
;;;; XSPE_LOONGARCH_SYS is on. It declares the memory again with the bus LA-ACC,
;;;; so core's MEM and SET-MEM in a body, whichever file it is in, become
;;;;
;;;;   (la-acc-read32 a)     -> (la-vread cpu a 32)
;;;;   (la-acc-write32 a v)  -> (la-vwrite cpu a 32 v)
;;;;
;;;; (mmu.lisp), each followed by the exit of the instruction when the access
;;;; faulted. They are macros because the exit is the body's own (the block LA-SEM,
;;;; defla.lisp). A body must load before it changes a register, and store last or
;;;; probe first (LA-PROBE-STORE), so that a fault leaves the state as it was.
;;;;
;;;; The 128- and 256-bit accesses are the vector registers': the parts are
;;;; translated before the first is stored.

(in-package :isa.loongarch)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun la-acc-read-form (n a)
    (let ((v (gensym "V")))
      `(let ((,v (wrap ,n (la-vread cpu (wrap 64 ,a) ,n))))
         (la-exc-exit)
         ,v)))
  (defun la-acc-write-form (n a v)
    `(progn (la-vwrite cpu (wrap 64 ,a) ,n (wrap 64 ,v)) (la-exc-exit) nil)))

(defmacro la-acc-read8 (a) (la-acc-read-form 8 a))
(defmacro la-acc-read16 (a) (la-acc-read-form 16 a))
(defmacro la-acc-read32 (a) (la-acc-read-form 32 a))
(defmacro la-acc-read64 (a) (la-acc-read-form 64 a))
(defmacro la-acc-write8 (a v) (la-acc-write-form 8 a v))
(defmacro la-acc-write16 (a v) (la-acc-write-form 16 a v))
(defmacro la-acc-write32 (a v) (la-acc-write-form 32 a v))
(defmacro la-acc-write64 (a v) (la-acc-write-form 64 a v))

(defmacro define-la-wide-access (n)
  "LA-ACC-READn and -WRITEn for N = 128 or 256, in 64-bit parts, the low one at the lower address"
  (let ((parts (floor n 64)))
    `(progn
       (defmacro ,(intern (format nil "LA-ACC-READ~D" n) :isa.loongarch) (a)
         (let ((g (gensym "A")))
           `(let ((,g (wrap 64 ,a)))
              (logior ,@(loop for i below ,parts
                              collect `(ash (la-acc-read64 (wrap 64 (+ ,g ,(* 8 i)))) ,(* 64 i)))))))
       (defmacro ,(intern (format nil "LA-ACC-WRITE~D" n) :isa.loongarch) (a v)
         (let ((g (gensym "A")) (w (gensym "V")))
           `(let ((,g (wrap 64 ,a)) (,w ,v))
              (la-probe-store cpu ,g)
              (la-exc-exit)
              (la-probe-store cpu (logand (wrap 64 (+ ,g ,,(- (floor n 8) 1))) #xFFFFFFFFFFFFF000))
              (la-exc-exit)
              ,@(loop for i below ,parts
                      collect `(la-acc-write64 (wrap 64 (+ ,g ,(* 8 i))) (bit-field ,w ,(* 64 i) 64)))
              nil))))))

(define-la-wide-access 128)
(define-la-wide-access 256)

;; the memory again, through the bus: (mem 32 a) is (la-acc-read32 a)
(defmem loongarch :order :le :addr-width 64 :bus la-acc)

;;; ---- IOCSR: the machine's ([LAREF] 4.2.2; the registers in it are the chip's) -------------------------

(declaim (notinline la-iocsr-read la-iocsr-write))

(defun la-iocsr-read (addr bytes)
  "BYTES (1, 2, 4, 8) of the I/O control and status space at ADDR: a machine defines this again; no device reads 0"
  (declare (type (unsigned-byte 32) addr bytes) (ignore addr bytes))
  (the (unsigned-byte 64) 0))

(defun la-iocsr-write (addr bytes v)
  "BYTES of V to the I/O control and status space at ADDR: a machine defines this again"
  (declare (type (unsigned-byte 32) addr bytes) (type (unsigned-byte 64) v) (ignore addr bytes v))
  nil)
