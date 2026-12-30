;;;; bus.lisp - a machine's storage under the instructions: every access translated and checked (XSPE_S390_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after zdat.lisp, before any DEFS390 body expands, when the build's
;;;; machine sets XSPE_S390_BUS (src/sys/s390, src/sys/virt/s390x). The ISA's flat
;;;; tests run without it. With it, the memory is declared again with the bus
;;;; S390-ACC, so core's MEM and SET-MEM in each instruction's body become
;;;;
;;;;   (s390-acc-read32 a)     -> (z-read ...) on s370xa/esa390/zarch, (s370-vread ...) on s360/s370
;;;;   (s390-acc-write32 a v)  -> (z-write ...) on s370xa/esa390/zarch, (s370-vwrite ...) on s360/s370
;;;;
;;;; (zdat.lisp / dat.lisp: DAT, AR mode, prefixing, the main storage's size, key
;;;; protection, the R and C bits), each followed by the architecture's rule that an
;;;; access exception ends the instruction ([S370POP] 6-28, [ZPOP] 6-6, "Recognition
;;;; of Access Exceptions"): the body leaves (RAISE's exit, the S390-SEM block) with
;;;; the exception set, so nothing after the access is done. They are macros, not
;;;; functions, because the exit is the body's own and AR mode reads the base
;;;; register's AR in scope (S390-CUR-AR). An instruction that stores more than once
;;;; probes its operands first (PROBE-STORE / PROBE-FETCH), so the storage is not
;;;; changed when an exception is found.

(in-package :isa.s390)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *s390-bus-on* t))

(defmacro s390-acc-exit ()
  `(unless (= (s390-exc cpu) 0) (return-from s390-sem 0)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun s390-acc-read-form (n a)
    (let ((v (gensym "V")))
      `(let ((,v (wrap ,n (feature-case
                            (:s370xa (if (s390-ifetch-mode)
                                         (z-ifetch cpu ,a ,n (z-mode))
                                         (z-read cpu (s390-cur-ar) ,a ,n (z-mode))))
                            (t (s370-vread cpu ,a ,n (if (s390-ifetch-mode) +acc-ifetch+ +acc-fetch+)))))))
         (s390-acc-exit)
         ,v)))
  (defun s390-acc-write-form (n a v)
    `(progn
       (feature-case
         (:s370xa (z-write cpu (s390-cur-ar) ,a ,n (wrap 64 ,v) (z-mode)))
         (t (s370-vwrite cpu ,a ,n (wrap 64 ,v))))
       (s390-acc-exit)
       nil)))

(defmacro s390-acc-read8 (a) (s390-acc-read-form 8 a))
(defmacro s390-acc-read16 (a) (s390-acc-read-form 16 a))
(defmacro s390-acc-read32 (a) (s390-acc-read-form 32 a))
(defmacro s390-acc-read64 (a) (s390-acc-read-form 64 a))
(defmacro s390-acc-write8 (a v) (s390-acc-write-form 8 a v))
(defmacro s390-acc-write16 (a v) (s390-acc-write-form 16 a v))
(defmacro s390-acc-write32 (a v) (s390-acc-write-form 32 a v))
(defmacro s390-acc-write64 (a v) (s390-acc-write-form 64 a v))

(defmacro s390-acc-read128 (a)
  (let ((g (gensym "A")))
    `(let ((,g ,a))
       (logior (ash (s390-acc-read64 ,g) 64)
               (s390-acc-read64 (s390-mask-addr cpu (wrap 64 (+ ,g 8))))))))

(defmacro s390-acc-write128 (a v)
  (let ((g (gensym "A")) (w (gensym "V")))
    `(let ((,g ,a) (,w ,v))
       (probe-store ,g 16)
       (s390-acc-write64 ,g (bit-field ,w 64 64))
       (s390-acc-write64 (s390-mask-addr cpu (wrap 64 (+ ,g 8))) (wrap 64 ,w)))))

;; the memory again, through the bus: (mem 32 a) is (s390-acc-read32 a)
(defmem s390 :order :be :addr-width 64 :bus s390-acc)
