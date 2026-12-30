;;;; table.lisp - the form a PC model is described with (DEFPC) and what the build knows of a device by its name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A PC is a row of models.lisp: which processors its socket takes, its buses, its chipset, its RAM, the
;;;; devices on its board, its PCI slots, its firmware files. Nothing about a PC is code.
;;;;
;;;;   (defpc "p54tp4xe" "[i430FX] ASUS P/I-P54TP4XE"
;;;;     :type :socket7-3v :cpu (:socket5-7)          the machine's class, the sockets on the board
;;;;     :clock (LO HI) :millivolts (LO HI) :multiplier (LO HI) :not-cpu (..)   the limits of the socket
;;;;     :chipset :intel-430fx :bus (:isa :isa16 :pci)
;;;;     :ram (LO HI STEP) :nvram BYTES               RAM in KiB, the battery-backed RAM in bytes
;;;;     :flags (..)                                  what is on the board (:fdc, :ide-pri, :video ...)
;;;;     :kbc (DEVICE OPTION..) :kbc-p1 N :kbc-rom F  the keyboard controller, its input port's straps
;;;;     :gpio N :gpio-acpi N :gpio-default N         the straps software reads through the chipset or super I/O
;;;;     :video D :sound D :net D :ide D :scsi D      on-board devices of those kinds
;;;;     :devices (D (D OPTION..) ..)                 every other device on the board
;;;;     :pci-config :type-1 :pci-slots ((DEV KIND A B C D) ..)   PCI device numbers, INTA#..INTD#'s PIRQ (1-4)
;;;;     :bios ((ID NAME (MODE ADDR SIZE [:at OFFSET] FILE..)..)..))   firmware versions, the first the default
;;;;
;;;; A device name (:i430fx, :piix, :w83877 ..) means something only where the board has it:
;;;;
;;;;   (define-pc-device :i430fx :chip :i430fx)
;;;;
;;;; gives the facts (*PC-KEYS*) and features a row gets from it. A row that names a device with no such form
;;;; cannot start; it says which (facts.lisp, *PC-MISSING*).

(in-package :sys.pc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pc-select* '("i440fx")
    "XSPE_PC_MODELS (<build>/gen/pcsel.lisp): the ids of the PCs this build has, or :all")
  (defvar *pcs* nil "the rows of this build, the last first: (id name . props)")
  (defvar *pc-device-facts* (make-hash-table :test 'eq) "device keyword -> the plist of facts it gives")

  (defun register-pc (id name props)
    (when (or (eq *pc-select* :all) (member id *pc-select* :test #'string=))
      (setq *pcs* (cons (list* id name props) (remove id *pcs* :key #'car :test #'string=))))
    id)

  (defun pc-rows ()
    (when (and (listp *pc-select*) (/= (length *pcs*) (length *pc-select*)))
      (error "XSPE_PC_MODELS: models.lisp has no PC ~{~S~^, ~}"
             (remove-if (lambda (s) (member s *pcs* :key #'car :test #'string=)) *pc-select*)))
    (reverse *pcs*))

  (defun row-prop (row key &optional default) (getf (cddr row) key default)))

(defmacro defpc (id name &rest props)
  "a PC: ID as --model names it, NAME for people, PROPS (this file's head)"
  `(eval-when (:compile-toplevel :load-toplevel :execute) (register-pc ,id ,name ',props)))

(defmacro define-pc-device (names &rest facts)
  "the board has the device NAMES (a keyword or a list of them), which gives a row FACTS: keys of *PC-KEYS* with
   their values, :features a list of features, :options ((OPTION . facts)..) more facts an option of it adds"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (n ',(if (listp names) names (list names)))
       (setf (gethash n *pc-device-facts*) (list* :known t ',facts)))))
