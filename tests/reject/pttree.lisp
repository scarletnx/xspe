;; SPDX-License-Identifier: GPL-3.0-or-later
;; a page table level whose entry's page is smaller than what the entry covers
(in-package :core)
(defptentry tre-table (kind 1 0 :present :is 1) (next 31 12 :next :shift 12))
(defptentry tre-page (kind 1 0 :present :is 2) (frame 31 12 :target :shift 12))
(defptfmt tre :va-bits 32 :entry-bytes 4 :page-sizes ((:small 12))
  :levels ((:pd :index (31 22) :entries ((tre-page :page :small) (tre-table :next :pt)))
           (:pt :index (21 12) :entries ((tre-page :page :small)))))
(define-entry main "main" () nil)
