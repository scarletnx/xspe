;;;; misc.lisp - other makers: the super I/O and peripheral chips' registers, and what they do to the PC's memory map and ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Facts of 86Box's models of these chips ([86BOX] src/sio, commit 3434f88, GPL-2.0-or-later, by Miran Grca, Tiseno100,
;;;; RichardG, Jasmine Iwanek, Sarah Walker and the project's other authors), taken by writing and reading each
;;;; register of the model and noting what changed; src/dev/bus/chipset/chip.lisp has the form's meaning.

(in-package :dev.io.superio)

(defchip (:f82c710-pc5086
          :f82c710
          (:um866x :um82c862f :um866x-ide-pri)
          :wd76c10
          (:pc87310 :pcx73xx-ide))
  :out ((:ide0 #x1 () ())))

(defchip (:acc3221)
  :index (#xF2 #xF3
     (0 (#xBC #xFF #xFF #x00)))
  :out ((:ide0 #x0 () ())))
