;;;; chipset.lisp - tests of the chips' engine: the 440FX's PAM and SMRAM, index ports, keys, a second write, refusals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.bus.chipset)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun board (&rest names)
  (chips-clear)
  (dolist (n names) (check (format nil "~S is described and fits" n) (chips-add (chip-index n)) 1))
  (chips-power-on))

(check "a chip nothing describes" (chip-known-p :no-such-chip) nil)

;; [440FX] 3.2.18: PAM0 bits 5:4 are F0000h-FFFFFh, PAM1's low nibble C0000h-C3FFFh; bit 0 reads, bit 1 writes
(board :i440fx :piix3)
(check "the host bridge's ID" (logand (chips-pci-read 0 0 0 0) #xFFFF) #x8086)
(check "no device of another kind" (chips-pci-read 2 0 0 0) #xFFFFFFFF)
(check "F0000h is the firmware's after reset" (chips-ram-p #xF0000 0) nil)
(chips-pci-write 0 0 0 #x58 #x00003000 #x0000FF00)
(check "PAM0 30h: RAM both ways" (list (chips-ram-p #xF0000 0) (chips-ram-p #xFFFFF 1) (chips-ram-p #xEFFFF 0)) '(t t nil))
(chips-pci-write 0 0 0 #x58 #x00020000 #x00FF0000)
(check "PAM1 02h: writes alone" (list (chips-ram-p #xC0000 0) (chips-ram-p #xC3FFF 1) (chips-ram-p #xC4000 1)) '(nil t nil))
(check "the PIIX3 at its own place" (logand (chips-pci-read 3 0 0 0) #xFFFF) #x8086)
(chips-pci-write 0 0 0 0 0 #xFFFFFFFF)
(check "the ID does not take a write" (logand (chips-pci-read 0 0 0 0) #xFFFF) #x8086)
(check "BIOSCS# is not for writes after reset" (chips-out +out-bios-write+) 0)
(chips-pci-write 3 0 0 #x4C #x00040000 #x00FF0000)
(check "XBCS bit 2 lets them through" (chips-out +out-bios-write+) 1)

;; a super I/O: closed until its key, closed again after AAh
(progn
  (board '(:fdc37c6xx :fdc37c665))
  (check "closed" (chips-port-p #x3F1) nil)
  (chips-port-write #x3F0 #x55) (chips-port-write #x3F0 #x55)
  (check "open after 55h 55h" (chips-port-p #x3F1) t)
  (chips-port-write #x3F0 #x01)
  (check "the index reads back" (chips-port-read #x3F0) 1)
  (chips-port-write #x3F0 #xAA)
  (check "closed after AAh" (chips-port-p #x3F1) nil))

;; the M1429: shadowing is behind the lock in register 03h
(defun put (r v) (chips-port-write #x22 r) (chips-port-write #x23 v))
(board :ali1429)
(put #x13 #x80) (put #x14 #x03)
(check "locked: F8000h stays the firmware's" (chips-ram-p #xF8000 0) nil)
(put #x03 #xC5) (put #x13 #x80) (put #x14 #x01)
(check "unlocked: reads of F8000h from RAM" (list (chips-ram-p #xF8000 0) (chips-ram-p #xF8000 1) (chips-ram-p #xF0000 0)) '(t nil nil))
(put #x14 #x02)
(check "and writes alone" (list (chips-ram-p #xF8000 0) (chips-ram-p #xF8000 1)) '(nil t))
;; the M1489 has PCI registers too: the shadow's bits are the index registers'
(board :ali1489)
(put #x03 #xC5) (put #x14 #x9C)
(check "M1489: F0000h read from RAM" (list (chips-ram-p #xF0000 0) (chips-ram-p #xF0000 1) (chips-ram-p #xE0000 0)) '(t nil nil))
(put #x14 #xBC)
(check "and written" (list (chips-ram-p #xF0000 0) (chips-ram-p #xF0000 1)) '(t t))
(put #x03 #x00) (put #x14 #x00)
(check "locked again" (chips-ram-p #xF8000 1) t)

;; the ends of the RAM rows: 32 MiB of the 512 MiB a 430HX board takes, 16 MiB of a 430NX's 1 GiB
(defun rows (first n) (loop for k below n collect (ldb (byte 8 (* 8 (logand (+ first k) 3))) (chips-pci-read 0 0 0 (logand (+ first k) #xFC)))))
(board :i430hx) (chips-wire-rows 32 512)
(check "32 MiB in four pairs, 4 MiB a row" (rows #x60 8) '(1 2 3 4 5 6 7 8))
(chips-pci-write 0 0 0 #x60 #xFFFFFFFF #xFFFFFFFF)
(check "they take no writes" (rows #x60 2) '(1 2))
(board :i430nx) (chips-wire-rows 1024 1024)
(check "1 GiB: bits 8 and 9 beside them" (list (rows #x60 8) (rows #x68 4)) '((#x80 0 #x80 0 #x80 0 #x80 0) (#x10 #x21 #x32 #x03)))
(board :ali1531) (chips-wire-rows 24 1024)
(check "24 MiB: the last MiB of each row" (rows #x60 8) '(3 0 7 0 11 0 15 0))

;; every description fits the engine alone, and its rules run
(dolist (c (chip-list))
  (chips-clear)
  (unless (= (chips-add (chip-index (caar c))) 1) (error "FAIL ~S does not fit" (caar c)))
  (chips-power-on))
(format t "ok ~D descriptions power on~%" (length (chip-list)))
