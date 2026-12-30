;;;; umc.lisp - UMC: the super I/O and peripheral chips' registers, and what they do to the PC's memory map and ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Facts of 86Box's models of these chips ([86BOX] src/sio, commit 3434f88, GPL-2.0-or-later, by Miran Grca, Tiseno100,
;;;; RichardG, Jasmine Iwanek, Sarah Walker and the project's other authors), taken by writing and reading each
;;;; register of the model and noting what changed; src/dev/bus/chipset/chip.lisp has the form's meaning.

(in-package :dev.io.superio)

(defchip ((:um866x :um82c863f :um866x-ide-pri))
  :index (#x108 #x109 :key-port #x108 :keys (#xAA)
     (0 (#xC0 #xC0 #x1F #x1F) (#xC1 #xC1 #xFF #x1F)))
  :out ((:ide0 #x1 ((#xC0 4)) (#x0 #x1))
        (:ide0-base #x1F0 ((#xC1 4)) (#x170 #x1F0))
        (:ide0-side #x3F6 ((#xC1 4)) (#x376 #x3F6))))

(defchip ((:um866x :um8663bf))
  :index (#x108 #x109 :key-port #x108 :keys (#xAA)
     (0 (#xC0 #xC0 #x1F #x0F) (#xC1 #xC1 #xFF #x1F) (#xC2 #xC4 #xFF #x00))))

(defchip ((:um866x :um8663af))
  :index (#x108 #x109 :key-port #x108 :keys (#xAA)
     (0 (#xC0 #xC0 #x1F #x0F) (#xC1 #xC1 #xFF #x1F) (#xC2 #xC3 #xFF #x00))))

(defchip ((:um8669f #x0))
  :index (#x108 #x109 :key-port #x108 :keys (#xAA)
     (0 (#xC0 #xC2 #xFF #x00))))
