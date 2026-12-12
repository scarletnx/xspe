;;;; cdc3300.lisp - the CDC 3300 (3000 lower series): 262,144 words of 24-bit one's-complement core,
;;;;                one 24-bit instruction per word, 16x2K Page Index File relocation and storage protect.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cdc48)

(defcdc48 cdc3300
  :doc "CDC 3300: 24-bit one's complement, 262,144 words, 16x2K Page Index File relocation and storage protect"
  :mwords 262144
  :word-bits 24
  :features (:word24 :paged))
