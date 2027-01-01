;;;; pages.lisp - the pages that an AArch32 CPU's MMU found, kept for recompiled code (the a32-pages switch).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As the A57's data pages (src/isa/arm/a64/mmu.lisp): two tables in the wide space, one for loads and one for stores,
;;;; of 64 entries by the page, each of two words: the page's virtual address (all ones: no page) and what makes a
;;;; virtual address of that page its physical one when added. DEFINE-GUEST-PAGE-MAP (core's mem.lisp) says what a
;;;; selector then takes a call of the bus for (bus.lisp, after which this file is loaded): an access of the wide space
;;;; where the table has the page and the address is a multiple of the access's size, both by the look-up's one comparison;
;;;; every other one is the interpreter's. So no recompiled access asks whether SCTLR.A wants its address aligned
;;;; (ARM-ALIGNMENT-ASKED): it is, and one that is not is read in pieces or raises where the interpreter runs it.
;;;;
;;;; The machine answers for what is there: it keeps a page (ARM-PAGE-KEEP) that is plain memory, a store's only while
;;;; nobody has to hear of a store to it, and lets the pages go (ARM-PAGES-FORGET) before a block runs for which one of
;;;; them may no longer be right. ARM-PAGES-CLEAR comes first: the wide space holds zeros, a page 0 that is not there.

(in-package :isa.a32)

;; the bus's memory again: what the accesses above name besides it is the wide space, by an address that has its bits
;; only
(defmem arm :order :le :addr-width 32 :bus arm-bus :space 64)

(defconstant +arm-pages-at+ (- (ash 1 (build-value :guest-space-bits 39)) #x30000)
  "the loads' table, below the A57's at the top of the wide space; the stores' is 1 KiB above it")
(declaim (type (simple-array (unsigned-byte 64) (2)) *arm-pages-kept*))
(defparameter *arm-pages-kept* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
  "of the loads' table and of the stores' the entries that have a page, a bit each")
(define-run-variables *arm-pages-kept*)

(defun arm-pages-clear ()
  "both tables with no page, whatever the wide space holds there"
  (dotimes (i 128) (wmem-write 64 (+ +arm-pages-at+ (* 16 i)) #xFFFFFFFFFFFFFFFF :le))
  (dotimes (i 2) (setf (aref *arm-pages-kept* i) 0))
  nil)

(defun arm-pages-forget ()
  "the pages kept go"
  (dotimes (k 2)
    (let ((kept (aref *arm-pages-kept* k)))
      (declare (type u64 kept))
      (loop
        (when (= kept 0) (return))
        (wmem-write 64 (+ +arm-pages-at+ (* 1024 k) (* 16 (ctz 64 kept))) #xFFFFFFFFFFFFFFFF :le)
        (setq kept (logand kept (- kept 1))))
      (setf (aref *arm-pages-kept* k) 0)))
  nil)

(defun arm-store-page-forget (page bits)
  "the stores' pages kept go whose memory's address is as PAGE in BITS"
  (declare (type u64 page bits))
  (let ((kept (aref *arm-pages-kept* 1)))
    (declare (type u64 kept))
    (loop
      (when (= kept 0) (return))
      (let* ((i (ctz 64 kept)) (e (+ +arm-pages-at+ 1024 (* 16 i))))
        (declare (type u32 i) (type u64 e))
        (when (= (logand (logxor page (wrap 64 (+ (wmem-read 64 e :le) (wmem-read 64 (+ e 8) :le)))) bits) 0)
          (wmem-write 64 e #xFFFFFFFFFFFFFFFF :le)
          (setf (aref *arm-pages-kept* 1) (logand (aref *arm-pages-kept* 1) (lognot (ash (the u64 1) i)))))
        (setq kept (logand kept (- kept 1))))))
  nil)

(defun arm-page-keep (va page store)
  "the page of VA is the plain memory at PAGE of the wide space, for loads (STORE 0) or stores (1)"
  (declare (type u32 va store) (type u64 page))
  (let* ((i (ldb (byte 6 12) va)) (vp (logand va #xFFFFF000)) (e (+ +arm-pages-at+ (* 1024 store) (* 16 i))))
    (declare (type u32 i vp) (type u64 e))
    (wmem-write 64 e vp :le)
    (wmem-write 64 (+ e 8) (wrap 64 (- page vp)) :le)
    (setf (aref *arm-pages-kept* store) (logior (aref *arm-pages-kept* store) (ash (the u64 1) i))))
  nil)

(defun arm-page-place (va size store)
  "where SIZE bytes at VA are in the wide space by the page kept for loads (STORE 0) or stores (1), all ones without one
   or where VA is no multiple of SIZE: what recompiled code asks (DEFINE-GUEST-PAGE-MAP), for the instructions of a block
   that the interpreter runs"
  (declare (type u32 va size store))
  (let ((e (+ +arm-pages-at+ (* 1024 store) (* 16 (ldb (byte 6 12) va)))))
    (declare (type u64 e))
    (if (= (wmem-read 64 e :le) (logand va (logior #xFFFFF000 (- size 1))))
        (wrap 64 (+ va (wmem-read 64 (+ e 8) :le)))
        #xFFFFFFFFFFFFFFFF)))

(defmacro define-arm-bus-pages (&environment env)
  "the bus's functions are accesses through the tables, in each instruction set of the first model, when that is an
   ARMv7. An older one has none, its accesses are the interpreter's: an ARMv6 with SCTLR.U 0 clears an address's low bits
   before the bus's call, so the look-up would find it aligned"
  (when (a32-has-in env :armv7)
    (flet ((name (way bits) (intern (format nil "ARM-BUS-~A~D" way bits) :isa.a32)))
      `(progn
         ,@(loop for isa in '(a32 t32 t16)
                 append (loop for bits in '(8 16 32 64)
                              for size = (list :bytes (floor bits 8))
                              collect `(define-guest-page-map ,isa ,(name "READ" bits) :address 0 :size ,size
                                         :at ,+arm-pages-at+)
                              collect `(define-guest-page-map ,isa ,(name "WRITE" bits) :address 0 :size ,size :value 1
                                         :at ,(+ +arm-pages-at+ 1024)))
                 collect `(define-guest-call-value ,isa (arm-alignment-asked cpu) 0))))))
(define-arm-bus-pages)
