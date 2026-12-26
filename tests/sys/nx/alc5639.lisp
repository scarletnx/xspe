;;;; alc5639.lisp - tests for the ALC5639 audio codec on I2C1 (1Ch): 16-bit registers, high byte first; its reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun bus () (ti2c-bus *i2c1*))
(defun rd (reg n) "N bytes from register REG on"
  (i2c-start (bus) #x1C 0) (i2c-put (bus) reg) (i2c-start (bus) #x1C 1)
  (let ((l (loop repeat n collect (i2c-get (bus))))) (i2c-stop (bus)) l))
(defun wr (reg hi lo)
  (i2c-start (bus) #x1C 0) (i2c-put (bus) reg) (i2c-put (bus) hi) (i2c-put (bus) lo) (i2c-stop (bus)))

(soc-reset)
(check "it answers its address" (i2c-start (bus) #x1C 0) 1)
(i2c-stop (bus))
(check "vendor and device, high byte first, the pointer going on" (rd #xFE 4) '(#x10 #xEC #x62 #x31))
(check "00h names the ALC5639" (logand (cadr (rd 0 2)) 6) 0)
(check "PWR_ANLG1 after reset" (rd #x63 2) '(#x00 #xC0))
(wr #x63 #xA8 #x10)
(check "PWR_ANLG1 written" (rd #x63 2) '(#xA8 #x10))
(check "the register as a word" (i2c-reg16 (bus) (i2c-find (bus) #x1C) #x63) #xA810)
(wr 0 0 0)
(check "a write to 00h resets it" (list (rd #x63 2) (cadr (rd 0 2))) '((#x00 #xC0) 8))
(check "the fuel gauge beside it: low byte first still"
       (progn (i2c-start (bus) #x36 0) (i2c-put (bus) 8) (i2c-start (bus) #x36 1)
              (let ((l (list (i2c-get (bus)) (i2c-get (bus))))) (i2c-stop (bus)) l))
       '(#x00 #x19))
