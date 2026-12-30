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

;; every description fits the engine alone, and its rules run
(dolist (c (chip-list))
  (chips-clear)
  (unless (= (chips-add (chip-index (caar c))) 1) (error "FAIL ~S does not fit" (caar c)))
  (chips-power-on))
(format t "ok ~D descriptions power on~%" (length (chip-list)))
