;;;; busmapslips.lisp - what a DEFBUSMAP table refuses, a form a line (devregslips.cmake runs each).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(defbusmap t1 (:bits 16 :sizes (8)) (ram 0 #x100 :ram 0))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (ram #xFF00 #x200 :ram 0))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (ram 0 #x100 :ram 0 :bank 3))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (ram 0 #x100 :ram 0 :read (foo off)))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (ram 0 #x100 :ram 0 :mirror 100))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (dev 0 #x100 :read (foo off) :from 4))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (dev 0 #x100 :read (if (= off 4) 1 (foo off))))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (dev 0 #x100 :read (foo off) :when (< a #x80)))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (ram 0 #x100 :ram 0) (late 0 #x80 :ram #x100))
(defbusmap t1 (:bits 8 :sizes (8) :open 0) (port (:decode #xC0 #x81) :read (foo off)))
(defbusmap t1 (:bits 16 :sizes (8 32) :open 0) (ram 0 #x100 :ram 0))
(defbusmap t1 (:bits 16 :sizes (8) :open 0) (dev 0 #x100 :read *tb-latch*))
