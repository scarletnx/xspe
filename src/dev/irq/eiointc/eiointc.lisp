;;;; eiointc.lisp - Loongson's extended I/O interrupt controller: 256 inputs, 8 lines to the core.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (hw/intc/loongarch_extioi.c and its header; [LS3A5000] ch. 11.2 describes the same registers). The
;;;; offsets are from IOCSR 1400h, where the registers begin; 32-bit words:
;;;;
;;;;   0A0h..0BFh  NODETYPE  stored
;;;;   0C0h..0C7h  IPMAP     a byte for each 32 inputs: its lowest set bit is the output line, 0 for none in bits 3:0
;;;;   200h..21Fh  ENABLE    an input whose bit is 0 does not reach the core
;;;;   280h..29Fh  BOUNCE    stored: the routing in turn between cores is not modelled
;;;;   400h..41Fh  COREISR   the inputs delivered to this core; a 1 written clears the bit
;;;;   800h..8FFh  COREMAP   a byte an input: which core. One core is described, and it takes every input
;;;;
;;;; An input that rises while enabled, and one that is up when it is enabled, sets its COREISR bit; it falls with the
;;;; input or by the write. An output line is up while a COREISR bit of a group that IPMAP sends to it is set (DEV-IRQ,
;;;; a bit a line). An input still up after the write is delivered again when its source raises it again, which the PCH-PIC
;;;; does when its mask is taken off.
;;;;
;;;; The hypervisor's extension ([QEMU]: EXTIOI_VIRT_*) is two words elsewhere in the IOCSR space: the features offered
;;;; and the ones configured. The configuration is refused while the controller is enabled by it, but for 0.

(in-package :dev.irq.eiointc)

(defconstant +eiointc-irqs+ 256)
(defconstant +virt-features+ #x0B)       ; 0 the extension, 1 enable option, 3 core encoding
(defconstant +virt-enable+ 1)

(defstruct (eiointc (:include dev) (:conc-name eio-))
  (nodetype (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (ipmap (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (enable (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (bounce (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (input (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))      ; the inputs' levels
  (coreisr (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (coremap (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (virt 0 :type u32))                    ; the extension's configuration

(defun group-line (e g)
  "the output line of the inputs 32 G and up"
  (declare (type eiointc e) (type u32 g))
  (let ((b (logand (ash (aref (eio-ipmap e) (ash g -2)) (- (* 8 (logand g 3)))) 15)))
    (declare (type u32 b))
    (if (= b 0) 0 (ctz 32 b))))

(defun eiointc-update (e)
  (declare (type eiointc e))
  (let ((lines 0))
    (declare (type u32 lines))
    (dotimes (g 8)
      (when (/= (aref (eio-coreisr e) g) 0)
        (setq lines (logior lines (ash 1 (group-line e g))))))
    (setf (dev-irq e) lines))
  nil)

(defun eiointc-enabled (e g old)
  "group G's ENABLE went from OLD to what it is: the inputs that are up come and go with it"
  (declare (type eiointc e) (type u32 g old))
  (let ((new (aref (eio-enable e) g)) (up (aref (eio-input e) g)))
    (declare (type u32 new up))
    (setf (aref (eio-coreisr e) g)
          (logandc2 (logior (aref (eio-coreisr e) g) (logand up (logandc2 new old)))
                    (logand up (logandc2 old new))))
    (eiointc-update e))
  nil)

(defdevice eiointc :size #x1000 :width 32 :order :le :lanes t :state (eiointc e :declared t))
(defdevreg eiointc nodetype (#x0A0 :count 8) :place (aref (eio-nodetype e) i) :reset 0)
(defdevreg eiointc ipmap    (#x0C0 :count 2) :place (aref (eio-ipmap e) i) :reset 0 :write ((eiointc-update e)))
(defdevreg eiointc enable   (#x200 :count 8) :place (aref (eio-enable e) i) :reset 0 :write ((eiointc-enabled e i old)))
(defdevreg eiointc bounce   (#x280 :count 8) :place (aref (eio-bounce e) i) :reset 0)
(defdevreg eiointc coreisr  (#x400 :count 8) :place (aref (eio-coreisr e) i) :reset 0 :fields ((is 0 32 :w1c))
  :write ((eiointc-update e)))
(defdevreg eiointc coremap  (#x800 :count 64) :place (aref (eio-coremap e) i) :reset 0)
(define-device-access eiointc)

(defun eiointc-reset (e)
  (declare (type eiointc e))
  (dev-reset e)
  (eiointc-registers-reset e)
  (dotimes (g 8) (setf (aref (eio-input e) g) 0))
  (setf (eio-virt e) 0)
  nil)

(defun eiointc-set-irq (e irq level)
  "input IRQ (0 to 255) driven to LEVEL"
  (declare (type eiointc e) (type u32 irq level))
  (when (< irq +eiointc-irqs+)
    (let ((g (ash irq -5)) (bit (wrap 32 (ash 1 (logand irq 31)))))
      (declare (type u32 g bit))
      (if (/= level 0)
          (setf (aref (eio-input e) g) (logior (aref (eio-input e) g) bit)
                (aref (eio-coreisr e) g) (logior (aref (eio-coreisr e) g) (logand bit (aref (eio-enable e) g))))
          (setf (aref (eio-input e) g) (logandc2 (aref (eio-input e) g) bit)
                (aref (eio-coreisr e) g) (logandc2 (aref (eio-coreisr e) g) bit)))
      (eiointc-update e)))
  nil)

(defun eiointc-virt-features () "the extension's features" +virt-features+)
(defun eiointc-virt-config (e) "the extension's configuration" (declare (type eiointc e)) (eio-virt e))

(defun eiointc-virt-configure (e v)
  "the extension's configuration written V -> 1, or 0 when it is refused"
  (declare (type eiointc e) (type u32 v))
  (if (and (logbitp +virt-enable+ (eio-virt e)) (/= v 0))
      0
      (progn (setf (eio-virt e) (logand v +virt-features+)) 1)))
