;;;; dump.lisp - a dumped table set served in place of a machine's, or merged over it, its pointers made again.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A real board's tables (an acpidump of an HP or Dell machine: binary tables, acpidump's text or a RAM image,
;;;; input.lisp) become the set a machine serves: SET-APPLY-DUMP takes them after FORM-SET has made the machine's
;;;; own. REPLACE 1: the dumped tables alone. REPLACE 0: the machine's, each table of the dump in place of the
;;;; machine's of its signature, an SSDT of the dump added to the machine's. The dump's RSDP, RSDT and XSDT are
;;;; not copied: they are made again (an XSDT when the dump or the machine has one, else an RSDT; their headers
;;;; the dump's when it has them), listing every table but the FACS and the DSDT, and the FADT's FACS and DSDT
;;;; pointers ([ACPI66] 5.2.9: FIRMWARE_CTRL, DSDT, X_FIRMWARE_CTRL, X_DSDT; each given in the table set again,
;;;; the 32-bit one when neither was) are pointed at the set's. Every checksum and the table-loader script are
;;;; then made as FORM-SET makes them (loader.lisp). Addresses inside the dumped AML (an OperationRegion over a
;;;; table, say) are not moved: they name the board's memory, not the set's.

(in-package :lib.acpi)

(defconstant +src-max+ 64)
(declaim (type (simple-array u32 (64)) *src-ea* *src-len*) (type u32 *src-count*))
(defparameter *src-ea* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *src-len* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *src-count* 0)

(defun src-add (ea len replace-sig)
  "table EA (LEN bytes) to the sources; when REPLACE-SIG is 1, in place of the first of its signature"
  (declare (type u32 ea len) (type u8 replace-sig))
  (let ((at -1) (s (le-read ea 4)))
    (declare (type s32 at) (type u32 s))
    (when (= replace-sig 1)
      (dotimes (k *src-count*) (when (and (< at 0) (= (le-read (aref *src-ea* k) 4) s)) (setq at k))))
    (cond ((>= at 0) (setf (aref *src-ea* at) ea (aref *src-len* at) len))
          ((< *src-count* +src-max+)
           (setf (aref *src-ea* *src-count*) ea (aref *src-len* *src-count*) len)
           (setq *src-count* (+ *src-count* 1)))
          (t (format t "acpi: more than 64 tables in the set~%") (setq *form-bad* 1))))
  nil)

(defun fadt-repoint (f flen lo hi s)
  "the FADT at F (FLEN bytes): its 32-bit pointer at LO and 64-bit one at HI (0: none) to the set's table of
   signature S, in the set again; both 0 when the set has none"
  (declare (type u32 f flen lo hi s))
  (let ((has-hi (if (and (/= hi 0) (>= flen (+ hi 8))) 1 0)) (there (set-find s)))
    (declare (type u8 has-hi) (type u32 there))
    (let ((was-lo (le-read (+ f lo) 4)) (was-hi (if (= has-hi 1) (le-read (+ f hi) 8) 0)))
      (declare (type u64 was-lo was-hi))
      (le-write (+ f lo) 4 0)
      (when (= has-hi 1) (le-write (+ f hi) 8 0))
      (unless (= there 0)
        (when (or (/= was-lo 0) (= was-hi 0)) (set-fix-sig (+ f lo) 4 s))
        (when (and (= has-hi 1) (/= was-hi 0)) (set-fix-sig (+ f hi) 8 s)))))
  nil)

(defun root-header (ea s from)
  "the header of a new RSDT or XSDT (signature S) at EA: FROM's (a table's address, or 0 for this library's)"
  (declare (type u32 ea s from))
  (if (/= from 0)
      (dotimes (k +hdr-size+) (mem-write 8 (+ ea k) (mem-read 8 (+ from k))))
      (progn (le-write (+ ea 8) 1 1) (le-write (+ ea 10) 6 (sig "XSPE  ")) (le-write (+ ea 16) 4 (sig "XSPE"))
             (le-write (+ ea 20) 4 s) (le-write (+ ea 24) 4 1) (le-write (+ ea 28) 4 (sig "XSPE"))
             (le-write (+ ea 32) 4 1) (acpi-header-options ea)))
  (le-write ea 4 s)
  nil)

(defun set-apply-dump (ea len replace capacity)
  "the dumped tables of the LEN bytes at EA over the set FORM-SET made (REPLACE 1: in place of it) -> 0, or -1
   (said); the set's files as FORM-SET leaves them, etc/acpi/tables CAPACITY bytes at most"
  (declare (type u32 ea len replace capacity))
  (let ((d-rsdp 0) (d-rsdt 0) (d-xsdt 0) (m-rsdt 0) (m-xsdt 0) (blob (stage-alloc capacity)))
    (declare (type u32 d-rsdp d-rsdt d-xsdt m-rsdt m-xsdt blob))
    (setq *src-count* 0 *form-bad* 0 *in-count* 0 *in-mapped* 0)
    ;; the machine's tables, unless replaced
    (dotimes (k *st-count*)
      (let ((s (aref *st-sig* k)) (t1 (aref *st-ea* k)))
        (declare (type u32 s t1))
        (cond ((= s (sig "RSDT")) (setq m-rsdt t1))
              ((= s (sig "XSDT")) (setq m-xsdt t1))
              ((= replace 0) (src-add t1 (le-read (+ t1 4) 4) 0)))))
    (cond ((or (= blob 0) (< (acpi-input-load ea len) 0) (= *in-count* 0))
           (format t "acpi: the dumped tables cannot be read~%") (setq *form-bad* 1))
          (t
           (dotimes (k *in-count*)
             (let* ((t1 (in-table-ea k)) (n (in-table-len k)) (s (le-read t1 4)))
               (declare (type u32 t1 n s))
               (cond ((= (le-read t1 8) (sig "RSD PTR ")) (setq d-rsdp t1))
                     ((= s (sig "RSDT")) (setq d-rsdt t1))
                     ((= s (sig "XSDT")) (setq d-xsdt t1))
                     (t (src-add t1 n (if (= s (sig "SSDT")) 0 1))))))
           ;; the new etc/acpi/tables
           (setq *st-count* 0 *fx-count* 0 *set-tables* blob)
           (ao-begin blob capacity)
           (dotimes (k *src-count*)
             (let ((t1 (aref *src-ea* k)) (n (aref *src-len* k)))
               (declare (type u32 t1 n))
               (ao-align (if (= (le-read t1 4) (sig "FACS")) 64 8))
               (let ((at *ao-pos*))
                 (declare (type u32 at))
                 (ao-copy t1 n)
                 (when (and (= *ao-full* 0) (< *st-count* +set-max+))
                   (setf (aref *st-ea* *st-count*) at (aref *st-sig* *st-count*) (le-read at 4))
                   (setq *st-count* (+ *st-count* 1))))))
           (let ((f (set-find (sig "FACP"))))
             (declare (type u32 f))
             (unless (= f 0)
               (let ((flen (le-read (+ f 4) 4)))
                 (declare (type u32 flen))
                 (fadt-repoint f flen 36 (if (>= flen 140) 132 0) (sig "FACS"))
                 (fadt-repoint f flen 40 (if (>= flen 148) 140 0) (sig "DSDT")))))
           ;; the RSDT and the XSDT made again
           (let ((x (if (or (/= d-xsdt 0) (and (= replace 0) (/= m-xsdt 0))) 1 0))
                 (r (if (or (/= d-rsdt 0) (and (= replace 0) (/= m-rsdt 0))) 1 0)))
             (declare (type u8 x r))
             (when (and (= x 0) (= r 0)) (setq r 1))
             (dotimes (pass 2)
               (when (= (if (= pass 0) r x) 1)
                 (let ((s (if (= pass 0) (sig "RSDT") (sig "XSDT")))
                       (from (if (= pass 0) (if (/= d-rsdt 0) d-rsdt (if (= replace 0) m-rsdt 0))
                                 (if (/= d-xsdt 0) d-xsdt (if (= replace 0) m-xsdt 0)))))
                   (declare (type u32 s from))
                   (ao-align 8)
                   (let ((at *ao-pos*))
                     (declare (type u32 at))
                     (ao-zero +hdr-size+)
                     (unless (= *ao-full* 1)
                       (root-header at s from)
                       (set-auto-entries (if (= pass 0) 4 8))
                       (le-write (+ at 4) 4 (- *ao-pos* at))
                       (when (< *st-count* +set-max+)
                         (setf (aref *st-ea* *st-count*) at (aref *st-sig* *st-count*) s)
                         (setq *st-count* (+ *st-count* 1))))))))
             (setq *set-tables-size* (- *ao-pos* blob))
             (when (= *ao-full* 1) (format t "acpi: the tables do not fit~%") (setq *form-bad* 1))
             ;; the RSDP made again: revision 2 with an XSDT; the dump's OEM ID when it has an RSDP
             (let ((p *set-rsdp*) (n (if (= x 1) 36 20)))
               (declare (type u32 p n))
               (dotimes (k 36) (mem-write 8 (+ p k) 0))
               (le-write p 8 (sig "RSD PTR "))
               (if (/= d-rsdp 0)
                   (dotimes (k 6) (mem-write 8 (+ p 9 k) (mem-read 8 (+ d-rsdp 9 k))))
                   (le-write (+ p 9) 6 (sig "XSPE  ")))
               (acpi-rsdp-options p)
               (mem-write 8 (+ p 15) (if (= x 1) 2 0))
               (when (= x 1) (le-write (+ p 20) 4 36))
               (setq *set-rsdp-size* n)
               (when (= r 1) (set-fix-sig (+ p 16) 4 (sig "RSDT")))
               (when (= x 1) (set-fix-sig (+ p 24) 8 (sig "XSDT")))))
           (when (= *form-bad* 0) (set-link *set-tn* *set-rn* *set-loader*)))))
  (if (= *form-bad* 0) 0 -1))

(defun acpi-set-options (capacity)
  "after FORM-SET: the dumped set the command line names (--acpi-tables, --acpi-merge; option.lisp) applied ->
   0, or -1 (said)"
  (declare (type u32 capacity))
  (let ((i (if (/= *opt-acpi-tables* +opt-none+) *opt-acpi-tables* *opt-acpi-merge*)))
    (declare (type u32 i))
    (if (= i +opt-none+)
        0
        (let ((name (stage-alloc 4096)))
          (declare (type u32 name))
          (let ((n (host-arg i name 4000)))
            (declare (type s32 n))
            (if (< n 0)
                -1
                (let ((ea (acpi-load-file name n)))
                  (declare (type u32 ea))
                  (if (= ea 0)
                      -1
                      (set-apply-dump ea *file-size* (if (= i *opt-acpi-tables*) 1 0) capacity)))))))))
