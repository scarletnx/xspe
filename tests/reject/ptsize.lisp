;; SPDX-License-Identifier: GPL-3.0-or-later
;; a format that gives a field of its entry bits again
(in-package :core)
(defptentry siz-pde (p 0 0 :present) (next 31 12 :next :shift 12))
(defptentry siz-pte (p 0 0 :present) (frame 31 12 :target :shift 12))
(defptfmt siz :va-bits 32 :entry-bytes 4 :page-sizes ((:small 12))
  :levels ((:pd :entry siz-pde :index (31 22)) (:pt :entry siz-pte :index (21 12)))
  :classes ((siz-pde (size 2 1 :size) (next 31 12 :next :shift 12))))
(define-entry main "main" () nil)
