;;;; ilink.lisp - tests of the i.LINK link controller on the IOP: its registers on the bus, its PHY's registers, its line 24.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The controller (src/sys/ps2/ilink.lisp) through the IOP's bus, as
;;;; [PCSX2] pcsx2/FW.cpp has it: control 2 ready after a write (a driver
;;;; that brings the link up waits for its bit 3), the node ID, a PHY
;;;; register written and read back, RRx on line 24 only when its mask has
;;;; it, the interrupt registers cleared by 1s, the reset.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun rd (a) (iop-io-read32 a))
(defun wr (a v) (iop-io-write32 a v))
(defun line24 () (ldb (byte 1 24) *iop-istat*))

(defun ilink-test-main ()
  (iop-cpu-reset)
  (let ((u *iop-io-unknown*))
    (check "control 2 reads 0 at reset, 8 (SCLK OK) after any write"
           (list (rd #x1F808410) (progn (wr #x1F808410 2) (rd #x1F808410))) '(0 8))
    (check "the node ID and 7Ch" (list (rd #x1F808400) (rd #x1F80847C)) '(#xFFC00001 #x10000001))
    (wr #x1F808408 #x00FF0000)
    (check "control 0 kept, its bus reset bit (23) cleared" (rd #x1F808408) #x007F0000)
    (check "none of these counts as a register not modelled" (- *iop-io-unknown* u) 0))
  (wr #x1F808414 #x40000A5C)
  (check "a PHY write: bits 30 and 0-15 cleared" (rd #x1F808414) 0)
  (wr #x1F808414 #x8A000000)
  (check "a PHY read without RRx's mask: register 10's 5Ch, its number, no interrupt"
         (list (rd #x1F808414) (rd #x1F808420) (line24)) (list #x0A000A5C 0 0))
  (wr #x1F808424 #x40000000)
  (wr #x1F808414 #x8A000000)
  (check "with the mask: RRx (interrupt 0's bit 30), line 24" (list (rd #x1F808420) (line24)) (list #x40000000 1))
  (wr #x1F808420 #x40000000)
  (check "interrupt 0 cleared by a write of its 1s; the mask kept" (list (rd #x1F808420) (rd #x1F808424))
         (list 0 #x40000000))
  (wr #x1F808530 #x12345678)
  (check "another register kept as written" (rd #x1F808530) #x12345678)
  (iop-cpu-reset)
  (wr #x1F808414 #x8A000000)
  (check "the IOP's reset clears the registers and the PHY's"
         (list (rd #x1F808530) (rd #x1F808424) (rd #x1F808414)) (list 0 0 #x0A000A00))
  nil)

(ilink-test-main)
