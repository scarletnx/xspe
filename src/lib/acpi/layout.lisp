;;;; layout.lisp - DEFINE-ACPI-LAYOUT: a table's or a subtable's fields, once, for the writer and the printer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A layout names the fields of a fixed table ([ACPI66] 5.2) or of a subtable (a MADT or SRAT entry, an MCFG
;;;; allocation) with their byte offsets and widths. From that one list the macro makes:
;;;;
;;;;   NAME-PRINT (ea len indent)   the fields that fit in LEN, as `:key value' pairs of the Lisp form, each on a
;;;;                                line of its own INDENT spaces in with its offset (INDENT 0: on one line)
;;;;   NAME-FIELD (ea len)          the field whose key is the LEN token bytes at EA (upper case) -> index, or -1
;;;;   NAME-PUT (base index sx)     the field INDEX at BASE set from the form's value SX -> 0, or -1 (said)
;;;;
;;;; and records the layout for DEFINE-ACPI-DISPATCH (tables.lisp), which makes the functions that go from a
;;;; signature, a subtable type or a form's head symbol to these. A field is (KEY OFFSET WIDTH [KIND]): KIND nil
;;;; an unsigned integer of WIDTH bytes, :ptr the same but a table's address (the table set links it,
;;;; loader.lisp), :gas a Generic Address Structure (WIDTH 12, [ACPI66] 5.2.3.2), :text WIDTH bytes of ASCII,
;;;; :res reserved (printed only when not zero). A table's header ([ACPI66] 5.2.6) is not in its layout: the
;;;; common code writes and prints it (tables.lisp).

(in-package :lib.acpi)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *acpi-layouts* nil
    "compile time: the layouts in order, each (name :sig s :type n :parent p :size n :hdr h :desc d)")

  (defun layout-plist (name) (cdr (assoc name *acpi-layouts*)))

  (defun field-key-string (key) (string-upcase (symbol-name key)))

  (defun field-key-print (key) (format nil ":~(~A~) " (symbol-name key)))

  (defun field-width (f) (if (eq (fourth f) :gas) 12 (third f))))

;; (tok= ea len "TEXT"): the LEN bytes at EA are TEXT (a literal)
(defmacro tok= (ea len s)
  `(and (= ,len ,(length s)) (bytes= ,ea ,s)))

(defmacro define-acpi-layout (name (&key sig type parent (hdr 0) desc) &body fields)
  "fields (KEY OFFSET WIDTH [KIND]); SIG the table's signature, or TYPE and PARENT for a subtable; HDR the bytes
   before the first field that the common code owns (36 for a table, 2 for a typed subtable, 0 else)"
  (let* ((size (reduce #'max (mapcar (lambda (f) (+ (second f) (field-width f))) fields)
                       :initial-value hdr))
         (pname (intern (format nil "~A-PRINT" (symbol-name name))))
         (fname (intern (format nil "~A-FIELD" (symbol-name name))))
         (sname (intern (format nil "~A-PUT" (symbol-name name)))))
    (setq *acpi-layouts*
          (append (remove name *acpi-layouts* :key #'car)
                  (list (list name :sig sig :type type :parent parent :size size :hdr hdr :desc desc))))
    `(progn
       (defun ,pname (ea len indent)
         (declare (type u32 ea len indent))
         ,@(loop for f in fields
                 for key = (first f)
                 for off = (second f)
                 for w = (field-width f)
                 for kind = (fourth f)
                 collect `(when (<= ,(+ off w) len)
                            ,(let ((show
                                     `(progn
                                        (if (= indent 0)
                                            (host-write-char 32)
                                            (progn (host-newline) (put-spaces indent)))
                                        (host-write-string ,(field-key-print key))
                                        ,(case kind
                                           (:gas `(put-gas (+ ea ,off)))
                                           (:text `(put-sig (le-read (+ ea ,off) ,w) ,w))
                                           (t `(put-hex (le-read (+ ea ,off) ,w))))
                                        (unless (= indent 0)
                                          (host-write-string ,(format nil "  #|~3,'0Xh|#" off))))))
                               (if (eq kind :res)
                                   `(unless (and (= (le-read (+ ea ,off) ,(min w 8)) 0)
                                                 ,@(when (> w 8) `((= (le-read (+ ea ,(+ off 8)) ,(- w 8)) 0))))
                                      ,show)
                                   show))))
         nil)
       (defun ,fname (ea len)
         (declare (type u32 ea len))
         (cond ,@(loop for f in fields for i from 0
                       collect `((tok= ea len ,(field-key-string (first f))) ,i))
               (t -1)))
       (defun ,sname (base index sx)
         (declare (type u32 base index sx))
         (case index
           ,@(loop for f in fields for i from 0
                   for off = (second f)
                   for w = (field-width f)
                   collect `(,i ,(case (fourth f)
                                   (:gas `(form-gas (+ base ,off) sx))
                                   (:text `(form-text (+ base ,off) ,w sx))
                                   (t `(form-int-field (+ base ,off) ,w sx)))))
           (t -1))))))

;;; ---- the Generic Address Structure ([ACPI66] 5.2.3.2, Table 5.1) ------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *gas-spaces*
    ;; the Address Space ID values ([ACPI66] Table 5.2; the same numbers as an OperationRegion's RegionSpace,
    ;; 19.6.100, except FFixedHW and PRM)
    '((0 "system-memory" "SystemMemory") (1 "system-io" "SystemIO") (2 "pci-config" "PCI_Config")
      (3 "embedded-control" "EmbeddedControl") (4 "smbus" "SMBus") (5 "system-cmos" "SystemCMOS")
      (6 "pci-bar-target" "PciBarTarget") (7 "ipmi" "IPMI") (8 "general-purpose-io" "GeneralPurposeIo")
      (9 "generic-serial-bus" "GenericSerialBus") (10 "pcc" "PCC") (11 "prm" "PlatformRtMechanism")
      (127 "functional-fixed-hw" "FFixedHW"))))

(defmacro define-space-names ()
  `(progn
     (defun put-space (v)
       "an address space id as its symbol of the form, else as a number"
       (declare (type u64 v))
       (case v
         ,@(loop for (n l) in *gas-spaces* collect `(,n (host-write-string ,l)))
         (t (put-hex v)))
       nil)
     (defun put-space-asl (v)
       "an address space id as ASL's keyword, else as a number"
       (declare (type u64 v))
       (case v
         ,@(loop for (n nil a) in *gas-spaces* collect `(,n (host-write-string ,a)))
         (t (put-0x v 2)))
       nil)
     (defun space-of-token (ea len)
       "the address space id the symbol (LEN upper-case bytes at EA) names, or -1"
       (declare (type u32 ea len))
       (cond ,@(loop for (n l) in *gas-spaces* collect `((tok= ea len ,(string-upcase l)) ,n))
             (t -1)))))

(define-space-names)

(defun put-gas (ea)
  "the 12-byte GAS at EA as (gas SPACE WIDTH OFFSET ACCESS ADDRESS)"
  (declare (type u32 ea))
  (host-write-string "(gas ") (put-space (mem-read 8 ea))
  (host-write-char 32) (host-write-dec (mem-read 8 (1+ ea)))
  (host-write-char 32) (host-write-dec (mem-read 8 (+ ea 2)))
  (host-write-char 32) (host-write-dec (mem-read 8 (+ ea 3)))
  (host-write-char 32) (put-hex (le-read (+ ea 4) 8))
  (host-write-char 41)
  nil)
