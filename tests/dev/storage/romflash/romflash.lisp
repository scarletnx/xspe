;;;; romflash.lisp - tests of the firmware's flash chips: identification, erase and program by each command set.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.storage.romflash)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~X, want ~X" label got want)))

(defvar *f* (make-romflash))
(defvar *at* #x10000)
(defun chip (part size &optional (inv 0))
  (dotimes (k size) (mem-write 8 (+ *at* k) #x5A))
  (romflash-attach *f* (flash-part part) *at* size inv))
(defun r (a) (romflash-read *f* a))
(defun w (&rest l) (loop for (a v) on l by #'cddr do (romflash-write *f* a v)))
(defun unlock (v) (w #x5555 #xAA #x2AAA #x55 #x5555 v))

;; Intel 28F001BX-T: 4 KiB parameter blocks at 1C000h and 1D000h, 8 KiB boot block at 1E000h
(chip :28f00xbx-t #x20000)
(check "contents" (list (r 0) (romflash-array-p *f*)) '(#x5A t))
(w 0 #x90)
(check "Intel's identification" (list (r 0) (r 1)) '(#x89 #x94))
(w 0 #xFF #x1C000 #x20 #x1C000 #xD0)
(check "ready after the erase" (r 0) #x80)
(w 0 #xFF)
(check "a 4 KiB block is ones, its neighbours not" (list (r #x1BFFF) (r #x1C000) (r #x1CFFF) (r #x1D000)) '(#x5A #xFF #xFF #x5A))
(w #x1C010 #x40 #x1C010 #x12 0 #xFF)
(check "a byte programmed" (r #x1C010) #x12)
;; with A16 inverted the same command at 0C000h erases what the CPU sees at 0C000h
(chip :28f00xbx-t #x20000 #x10000)
(w #x0C000 #x20 #x0C000 #xD0 0 #xFF)
(check "A16 inverted" (list (r #x0C000) (r #x0CFFF) (r #x0D000) (r #x1C000)) '(#xFF #xFF #x5A #x5A))

;; SST 29EE010: a page of 128 bytes
(chip :29ee010 #x20000)
(unlock #x90)
(check "SST's identification" (list (r 0) (r 1)) '(#xBF #x07))
(unlock #xF0)
(check "and out of it" (r 0) #x5A)
(unlock #xA0) (dotimes (k 128) (w (+ #x1000 k) k))
(check "a page" (list (r #x0FFF) (r #x1000) (r #x107F) (r #x1080)) '(#x5A 0 #x7F #x5A))
(w #x1000 #x33)
(check "a write without the way in" (r #x1000) 0)
(unlock #xA0) (w #x2000 1) (r #x2000) (unlock #x90)
(check "a short page ends at a poll" (r 0) #xBF)

;; SST 39SF020: 4 KiB sectors, a byte at a time; AMD's 29F002: 11 address lines, 8 KiB blocks near the top
(chip :39sf0x0 #x40000)
(unlock #x80) (w #x5555 #xAA #x2AAA #x55 #x3000 #x30)
(check "a sector" (list (r #x2FFF) (r #x3000) (r #x3FFF) (r #x4000)) '(#x5A #xFF #xFF #x5A))
(unlock #xA0) (w #x3001 #x21)
(check "a byte" (list (r #x3000) (r #x3001)) '(#xFF #x21))
(chip :am29f0x0 #x40000)
(w #x555 #xAA #x2AA #x55 #x555 #x90)
(check "AMD's identification" (list (r 0) (r 1)) '(#x01 #xB0))
(w 0 #xF0 #x555 #xAA #x2AA #x55 #x555 #x80 #x555 #xAA #x2AA #x55 #x3A000 #x30)
(check "AMD's 8 KiB block" (list (r #x39FFF) (r #x3A000) (r #x3BFFF) (r #x3C000)) '(#x5A #xFF #xFF #x5A))

;; Intel's 28F001BX-T: a word pushed onto a stack in the chip is no command
(chip :28f00xbx-t #x20000)
(w #x22F8 #xA6 #x22F9 #x97)
(check "bytes that are no command" (r #x22F8) #x5A)
(w #x100 #x40 #x101 #x00 #x102 #xFF)
(check "a program command and a byte elsewhere" (list (r #x100) (r #x101)) '(#x5A #x5A))

;; Catalyst 28F010: the whole chip
(chip :cat28f0x0 #x20000)
(w 0 #x90)
(check "Catalyst's identification" (list (r 0) (r 1)) '(#x31 #xB4))
(w 0 0 0 #x20 0 #x20)
(check "all of it is ones" (list (r 0) (r #x1FFFF)) '(#xFF #xFF))
(w #x100 #x40 #x100 #x77)
(check "one byte" (list (r #x100) (r #x101)) '(#x77 #xFF))
