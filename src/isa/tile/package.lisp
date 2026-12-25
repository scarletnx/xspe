;;;; package.lisp - Tilera TILE-Gx / TILEPro VLIW ISA package (src/isa/tile/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.tile
  (:use :cl :core)
  (:export #:tile #:make-tile
           #:tile-r #:tile-rnext #:tile-spr
           #:tile-cmpexch-val #:tile-ex0 #:tile-ex1 #:tile-cycles
           #:tile-pc #:tile-npc #:tile-exc #:tile-exc-arg
           #:+exc-none+ #:+exc-illegal+ #:+exc-swint+ #:+exc-nap+
           #:+treg-lr+ #:+treg-zero+
           #:tile-encodings #:tile-encoding-pipes
           #:tile-r-read #:tile-r-write #:tile-spr-read #:tile-spr-write
           #:tile-x0-execute #:tile-x1-execute #:tile-y0-execute #:tile-y1-execute #:tile-y2-execute
           #:tile-x0-decode #:tile-x1-decode #:tile-y0-decode #:tile-y1-decode #:tile-y2-decode
           #:tile-pack-x #:tile-pack-y
           #:tile-step #:tile-run
           #:tile-assemble #:tile-load-program
           #:tilegx-gcc #:tilepro-gcc #:tile-insn-cost #:tile-insn-cost-units))
