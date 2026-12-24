;;;; boards.lisp - the numbers of each board of tilevid.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tilevid)

;; the first 68000 board of CAVE: three maps, 256 sprites of 16 bytes, 16384 colours
(deftileboard cave "CAVE 1st generation: three maps and 256 sprites"
  :lines 240 :colours 16384 :registers 16 :scroll ((0 1) (2 3) (4 5)) :pal-mask #x3FF
  :entries 256 :stride 16 :code 2 :attr 0)
