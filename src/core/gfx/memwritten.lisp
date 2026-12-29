;;;; memwritten.lisp - which pages of guest memory were written since somebody last asked
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One question: HOST-MEM-WRITTEN gives a range's generation, a number that is larger than at the last question when a
;;;; page of the range was written since, by any thread or by a system call. Whoever copies the range keeps the number
;;;; that he was given BEFORE he read it, and the copy is good for as long as the question gives that number again. All
;;;; ones: it cannot be told, so the range counts as written (a host without such a question, memory that is mapped twice,
;;;; an address outside). POINT 0 asks the host each time. Another POINT is the caller's word that what he must see was
;;;; written before his first question with that number, so a page asked about at it need not be asked about again.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(host-mem-written-known host-mem-written host-mem-written-form host-mem-written-clock host-mem-written-note)))

(defhost host-mem-written-known () (unsigned-byte 32)
  0)                                    ; 1 when the host can tell; asked once, and the log says which way
(defhost host-mem-written ((ea (unsigned-byte 32)) (bytes (unsigned-byte 32)) (point (unsigned-byte 32)))
  (unsigned-byte 64)
  #xFFFFFFFFFFFFFFFF)
;; a host may have two ways: 1, the kernel is asked at each question, and 2, the first store to a page that was asked about
;; faults, so that a question costs a look. It takes the one that costs less for what is asked and written. FORM names one
;; to be used alone, for a test or a measure (0: again the cheaper) -> the one in use, 0 when the host has not that one
(defhost host-mem-written-form ((form (unsigned-byte 32))) (unsigned-byte 32)
  0)
;; a number of its own: larger than each generation given before, smaller than each that a later write gets
(defhost host-mem-written-clock () (unsigned-byte 64)
  1)
;; a device wrote the BYTES at EA past the processor's page tables: a card into guest memory that it was given
(defhost host-mem-written-note ((ea (unsigned-byte 32)) (bytes (unsigned-byte 32))) nil
  nil)
(lock-free-hosts host-mem-written-known host-mem-written host-mem-written-form host-mem-written-clock host-mem-written-note)
