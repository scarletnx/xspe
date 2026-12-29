;;;; keptemit.lisp - what an expansion of DEFINE-REC-EMITTERS tells the build, made and taken from the search cache.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two plans written here for the SPU: A's under a weakening, which GEN-GUARD notes, and SF's with more pool values
;;;; than an instruction has, which is said. keptemit.cmake runs this file twice on one cache.
(in-package :rec)

(core::defmodel build :family build :role :build :machine :test :mode :hle)
(core::defweakening kept-probe :what (:value :kept-probe) :when :always :page "A probe")

(defun op-node (op &rest children)
  (let ((tile (or (isel::x86-tile-of op) (error "no x86 tile ~S" op))))
    (list* :op op (getf tile :rkind) (getf tile :okinds) children)))

(defparameter *kept-plans*
  (let ((x '(:leaf (:reg isa.spu::ra))))
    (dotimes (i (+ +rec-pool-insn+ 8))
      (setq x (op-node 'isa.x86::pand.xmm.xmm/m128 x (list :leaf (+ #x10000 i)))))
    (list (list 'isa.spu::a
                (list 1 '((isel::weakened kept-probe isa.spu::gpr 1))
                      (list (cons '(:gpr isa.spu::rt)
                                  (op-node 'isa.x86::paddd.xmm.xmm/m128
                                           '(:leaf (:reg isa.spu::ra)) '(:leaf (:reg isa.spu::rb)))))
                      nil))
          (list 'isa.spu::sf (list 1 nil (list (cons '(:gpr isa.spu::rt) x)) nil)))))

(defun kept-noted-p () (and (member 'kept-probe (core::weakenings-taken)) t))

(setq *rec-weakening-tests* '((kept-probe . (= *kept-one* 1))))
(format t "noted before: ~S~%" (kept-noted-p))
(define-rec-emitters :spu :isa isa.spu::spu :prefix kept :decode isa.spu::spu-decode :plans *kept-plans*)
(format t "noted after: ~S~%" (kept-noted-p))

;; the same call under another test of the weakening is another expansion
(defun kept-tests ()
  "does the call's expansion ask *KEPT-ONE*, and *KEPT-OTHER*?"
  (let ((text (core::worker-print
               (macroexpand-1 '(define-rec-emitters :spu :isa isa.spu::spu :prefix kept :decode isa.spu::spu-decode
                                 :plans *kept-plans*)))))
    (list (and (search "*KEPT-ONE*" text) t) (and (search "*KEPT-OTHER*" text) t))))
(format t "tests: ~S~%" (kept-tests))
(setq *rec-weakening-tests* '((kept-probe . (= *kept-other* 1))))
(format t "tests: ~S~%" (kept-tests))
