;;;; simhdev.lisp - OpenSIMH DEC Ethernet (DEQNA/DELQA) and MSCP disk controllers for Alpha Clipper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped in Alpha Clipper PCI0 ISA I/O space (non-overlapping with IDE/VGA/COM1/PIC/PIT/RTC):
;;;;   #x0240..#x0243 : dev.storage.mscp (DEC MSCP/UDA50/KDA50 IP/SA registers, ISA IRQ 11)
;;;;   #x0300..#x030F : dev.net.deqna    (DEC DEQNA/DELQA Ethernet CSRs, ISA IRQ 10)

(in-package :sys.clipper)

(declaim (type dev.net.deqna:deqna *deqna*)
         (type dev.storage.mscp:mscp *mscp*))

(defparameter *deqna* (dev.net.deqna:make-deqna))
(defparameter *mscp* (dev.storage.mscp:make-mscp))

(defun clipper-simh-reset ()
  "Reset DEC DEQNA Ethernet and MSCP disk controllers."
  (dev.net.deqna:deqna-reset *deqna*)
  (dev.net.deqna:deqna-set-delqa *deqna* 1)
  (dev.storage.mscp:mscp-reset *mscp*)
  (dev.storage.mscp:mscp-set-controller *mscp* dev.storage.mscp:+mscp-ctlr-kda50+)
  nil)

(defun clipper-deqna-irq-p () (dev.net.deqna:deqna-irq-p *deqna*))
(defun clipper-mscp-irq-p () (dev.storage.mscp:mscp-irq-p *mscp*))

(defun clipper-simh-tick ()
  "Poll DEC DEQNA and MSCP controllers."
  (dev.net.deqna:deqna-tick *deqna*)
  (dev.storage.mscp:mscp-tick *mscp*)
  nil)

(defun clipper-simh-port-p (port)
  (declare (type u32 port))
  (or (and (>= port #x240) (<= port #x243))
      (and (>= port #x300) (<= port #x30F))))

(defun clipper-simh-io-read (port size)
  (declare (type u32 port size))
  (let ((sz (if (> size 2) 2 (max 1 size))))
    (declare (type u32 sz))
    (cond
      ((and (>= port #x240) (<= port #x243))
       (dev.storage.mscp:mscp-read-part *mscp* (- port #x240) sz))
      ((and (>= port #x300) (<= port #x30F))
       (dev.net.deqna:deqna-read-part *deqna* (- port #x300) sz))
      (t #xFFFF))))

(defun clipper-simh-io-write (port size v)
  (declare (type u32 port size v))
  (let ((sz (if (> size 2) 2 (max 1 size))))
    (declare (type u32 sz))
    (cond
      ((and (>= port #x240) (<= port #x243))
       (dev.storage.mscp:mscp-write-part *mscp* (- port #x240) sz v))
      ((and (>= port #x300) (<= port #x30F))
       (dev.net.deqna:deqna-write-part *deqna* (- port #x300) sz v))
      (t nil)))
  nil)
