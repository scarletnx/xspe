;;;; intel.lisp - Intel (and SMSC's SLC90E66): the super I/O and peripheral chips' registers, and what they do to the PC's memory map and ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Facts of 86Box's models of these chips ([86BOX] src/sio, commit 3434f88, GPL-2.0-or-later, by Miran Grca, Tiseno100,
;;;; RichardG, Jasmine Iwanek, Sarah Walker and the project's other authors), taken by writing and reading each
;;;; register of the model and noting what changed; src/dev/bus/chipset/chip.lisp has the form's meaning.

(in-package :dev.io.superio)

(defchip ((:i82091aa :i82091aa-26e))
  :index (#x26E #x26F
     (0 (#x00 #x00 #x00 #xA0) (#x01 #x01 #x00 #x00) (#x02 #x02 #x01 #x00) (#x03 #x03 #xF8 #x00) (#x04 #x0F #x00 #x00)
      (#x10 #x10 #x83 #x01) (#x11 #x11 #x0F #x00) (#x12 #x1F #x00 #x00) (#x20 #x20 #xEF #x00) (#x21 #x21 #x2F #x00)
      (#x22 #x2F #x00 #x00) (#x30 #x30 #x9F #x00) (#x31 #x31 #x1F #x02) (#x32 #x3F #x00 #x00) (#x40 #x40 #x9F #x00)
      (#x41 #x41 #x1F #x02) (#x42 #x4F #x00 #x00) (#x50 #x50 #x07 #x01))))

(defchip ((:i82091aa :i82091aa-022))
  :index (#x22 #x23
     (0 (#x00 #x00 #x00 #xA0) (#x01 #x01 #x00 #x00) (#x02 #x02 #x01 #x00) (#x03 #x03 #xF8 #x00) (#x04 #x0F #x00 #x00)
      (#x10 #x10 #x83 #x01) (#x11 #x11 #x0F #x00) (#x12 #x1F #x00 #x00) (#x20 #x20 #xEF #x00) (#x21 #x21 #x2F #x00)
      (#x22 #x2F #x00 #x00) (#x30 #x30 #x9F #x00) (#x31 #x31 #x1F #x02) (#x32 #x3F #x00 #x00) (#x40 #x40 #x9F #x00)
      (#x41 #x41 #x1F #x02) (#x42 #x4F #x00 #x00) (#x50 #x50 #x07 #x01))))

(defchip ((:i82091aa :i82091aa-022 :i82091aa-ide-sec))
  :index (#x22 #x23
     (0 (#x00 #x00 #x00 #xA0) (#x01 #x01 #x00 #x00) (#x02 #x02 #x01 #x00) (#x03 #x03 #xF8 #x00) (#x04 #x0F #x00 #x00)
      (#x10 #x10 #x83 #x01) (#x11 #x11 #x0F #x00) (#x12 #x1F #x00 #x00) (#x20 #x20 #xEF #x00) (#x21 #x21 #x2F #x00)
      (#x22 #x2F #x00 #x00) (#x30 #x30 #x9F #x00) (#x31 #x31 #x1F #x02) (#x32 #x3F #x00 #x00) (#x40 #x40 #x9F #x00)
      (#x41 #x41 #x1F #x02) (#x42 #x4F #x00 #x00) (#x50 #x50 #x07 #x01)))
  :out ((:ide1 #x1 ((#x50 0)) (#x0 #x1))
        (:ide1-base #x1F0 ((#x50 1)) (#x1F0 #x170))
        (:ide1-side #x3F6 ((#x50 1)) (#x3F6 #x376))))
