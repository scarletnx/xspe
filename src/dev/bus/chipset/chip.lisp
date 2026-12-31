;;;; chip.lisp - DEFCHIP: a chipset's or super I/O's registers and what their bits do, as data.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defchip (NAME ..)
;;;;     :pci (KIND CARD (FN RUN ..) ..)     a PCI device of the chip: the slot it is in (:northbridge, :southbridge ..)
;;;;     :index (IP DP [:ldn REG] [:key-port P :keys (B ..)] [:twice t] [:lock (REG V)] (BANK [:rest V] RUN ..) ..)
;;;;                                         registers behind an index and a data port; with :LDN one bank a logical
;;;;                                         device; with :KEYS open after those bytes, closed after AAh; :TWICE, a
;;;;                                         register changes at the second write of the data port in a row; :LOCK, the
;;;;                                         others change only while register REG, always writable, holds V
;;;;     :ram ((:read BASE SIZE BITS TRUTH) (:write ..) ..)   where the CPU meets RAM and not the bus
;;;;     :out ((OUTPUT DEFAULT BITS VALUES) ..))              SMRAM, the IDE channels, writes to the firmware's chip, the BIOS timer
;;;;     :rows (STYLE UNIT REG ..)           the registers of the RAM rows' ends, in UNIT MiB: STYLE :byte; :ext, with bits
;;;;                                         8 and 9 of two rows in each byte from the first + 8; :wide, with bits 8-11
;;;;                                         in the register after it; :wide-last, the same for the last unit's number
;;;;
;;;; A RUN is (FIRST LAST MASK RESET [W1C]): registers of the same writable bits, power-on value, bits cleared by a 1.
;;;; BITS are (REG BIT [FN [CARD]]), or (REG BIT :index) for the index registers of a chip with PCI ones too; TRUTH's
;;;; bit N, or VALUES' element N, is the answer when the bits, the first the
;;;; least, make the number N. :COMPLEX stands where more than eight bits decide: not described, the region stays the
;;;; bus's. A program finds the rows by what it can write and read back while it moves their ends about; here RAM does not
;;;; move, and :ROWS' registers tell what is installed from the start and take no writes, as [86BOX]'s do. What a register says of clocks, wait states or caches is kept and does nothing.

(in-package :dev.bus.chipset)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *chips* nil "the descriptions, the last first: (names . props)")
  (defvar *chip-kinds* '(:northbridge :northbridge-sec :agpbridge :southbridge :southbridge-ide :southbridge-pmu :southbridge-usb
                         :normal :video :hangul :ide :scsi :sound :modem :network :uart :usb :bridge :agp)
    "what a PCI slot is for")
  (defvar *chip-outs* '(:ide0 :ide1 :ide0-base :ide1-base :ide0-side :ide1-side
                        :smram :smram-host :smram-ram :smram-size :smram-open :bios-write :bios-timer))
  (defun chip-key (name) (if (consp name) name (list name)))
  (defun chip-list () (reverse *chips*))
  (defun chip-index (name)
    "the place of chip NAME, a keyword or (NAME OPTION ..), among the descriptions, or NIL"
    (or (position-if (lambda (c) (member (chip-key name) (car c) :test #'equal)) (chip-list))
        (position-if (lambda (c) (member (list (car (chip-key name))) (car c) :test #'equal)) (chip-list))
        ;; described with options only
        (position-if (lambda (c) (member (car (chip-key name)) (car c) :key #'car)) (chip-list))))
  (defun chip-known-p (name) (and (chip-index name) t))
  (defun chip-parts (name) (cddr (nth (chip-index name) (chip-list)))))

(defmacro defchip (names &rest props)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (push '(,(mapcar #'chip-key names) :list ,@(loop for (k v) on props by #'cddr collect (list k v))) *chips*)
     ',(car names)))
