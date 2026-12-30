;;;; check.lisp - the listed tables checked: lengths, checksums, entries, AML, and what points to what.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each table: its checksum ([ACPI66] 5.2.6; the RSDP's two, 5.2.5.3; none for the FACS, 5.2.10), its
;;;; length against its layout, its subtables' lengths (MADT 5.2.12, SRAT 5.2.16, MCFG [PCIFW30] 4.1.2), its AML
;;;; read whole and written again to the same bytes (DSDT, SSDT). From a memory image or a set, also: the RSDP's
;;;; RSDT and XSDT, their entries, the FADT's FACS and DSDT are tables of the right signature, the FADT's 32- and
;;;; 64-bit pointers agree where both are given ([ACPI66] 5.2.9: X_DSDT is used when it is not 0), the FACS is
;;;; 64-byte aligned.

(in-package :lib.acpi)

(declaim (type u32 *chk-problems*))
(defparameter *chk-problems* 0)

(defmacro chk (test k &rest items)
  "unless TEST, a problem of table K: ITEMS said after its signature"
  `(unless ,test
     (setq *chk-problems* (+ *chk-problems* 1))
     (host-write-string "  ")
     (if (= (le-read (aref *in-ea* ,k) 8) (sig "RSD PTR ")) (host-write-string "RSDP") (put-sig (le-read (aref *in-ea* ,k) 4) 4))
     (host-write-string ": ")
     ,@(mapcar (lambda (x) (if (stringp x) `(host-write-string ,x) x)) items)
     (host-newline)))

(defun chk-find (addr)
  "the listed table at physical ADDR, or -1"
  (declare (type u64 addr))
  (let ((r -1))
    (declare (type s32 r))
    (dotimes (k *in-count*) (when (and (< r 0) (= (aref *in-addr* k) addr)) (setq r k)))
    r))

(defun chk-points (k addr s what)
  "table K's pointer ADDR names a listed table of signature S (WHAT names the pointer: 0 RSDT, 1 XSDT, 2 an
   entry, 3 the DSDT, 4 the FACS)"
  (declare (type u32 k s what) (type u64 addr))
  (let ((j (chk-find addr)))
    (declare (type s32 j))
    (chk (and (>= j 0) (or (= s 0) (= (le-read (aref *in-ea* j) 4) s))) k
         (case what (0 (host-write-string "its RSDT")) (1 (host-write-string "its XSDT"))
           (2 (host-write-string "an entry")) (3 (host-write-string "its DSDT")) (t (host-write-string "its FACS")))
         " at " (put-hex addr) " is not "
         (if (>= j 0) (host-write-string "of that signature") (host-write-string "a table in the image"))))
  nil)

(defun chk-subtables (k ea len at typed size)
  "the subtables from AT fill the table to its end"
  (declare (type u32 k ea len at size) (type u8 typed))
  (let ((p at))
    (declare (type u32 p))
    (if (= typed 0)
        (chk (= (mod (- len at) size) 0) k "its entries are not a whole number of " (host-write-dec size) " bytes")
        (loop while (< p len) do
          (let ((n (if (< (+ p 1) len) (mem-read 8 (+ ea p 1)) 0)))
            (declare (type u32 n))
            (chk (and (>= n 2) (<= (+ p n) len)) k "a subtable at " (put-hex p) " has length " (host-write-dec n))
            (when (or (< n 2) (> (+ p n) len)) (setq n (- len p)))
            (setq p (+ p n))))))
  nil)

(defun chk-aml (k ea len)
  "the AML of DSDT or SSDT K read whole, and written again to the same bytes"
  (declare (type u32 k ea len))
  (setq *aml-bad* 0)
  (let ((root (aml-decode (+ ea 36) (- len 36))))
    (declare (type u32 root))
    (chk (= *aml-bad* 0) k "its AML could not be read whole")
    (when (= *aml-bad* 0)
      (let ((out (stage-alloc len)))
        (declare (type u32 out))
        (ao-begin out len)
        (aml-encode root)
        (let ((diff -1))
          (declare (type s64 diff))
          (dotimes (j (- len 36))
            (when (and (< diff 0) (/= (mem-read 8 (+ out j)) (mem-read 8 (+ ea 36 j)))) (setq diff j)))
          (chk (and (= *ao-full* 0) (= (- *ao-pos* out) (- len 36)) (< diff 0)) k
               "its AML written again differs (at " (put-hex (if (< diff 0) (- *ao-pos* out) diff)) ")")))))
  nil)

(defun acpi-check-tables ()
  "every listed table checked; each problem said on a line -> the problems' count"
  (setq *chk-problems* 0)
  (dotimes (k *in-count*)
    (let* ((ea (aref *in-ea* k)) (len (aref *in-len* k)) (s (le-read ea 4)) (id (acpi-layout-of-sig s))
           (rsdp (rsdp-p ea)) (before *chk-problems*))
      (declare (type u32 ea len s) (type s32 id) (type u32 before))
      (cond ((= (le-read ea 8) (sig "RSD PTR "))
             (chk rsdp k "the checksum of its first 20 bytes is wrong")
             (when (>= (mem-read 8 (+ ea 15)) 2)
               (chk (= (le-read (+ ea 20) 4) 36) k "its length is not 36")
               (chk (= (acpi-sum ea 36) 0) k "its extended checksum is wrong"))
             (when (= *in-mapped* 1)
               (when (/= (le-read (+ ea 16) 4) 0) (chk-points k (le-read (+ ea 16) 4) (sig "RSDT") 0))
               (when (and (= len 36) (/= (le-read (+ ea 24) 8) 0)) (chk-points k (le-read (+ ea 24) 8) (sig "XSDT") 1))))
            ((= s (sig "FACS"))
             (chk (>= (le-read (+ ea 4) 4) 64) k "its length is under 64")
             (when (= *in-mapped* 1) (chk (= (logand (aref *in-addr* k) 63) 0) k "it is not 64-byte aligned")))
            (t
             (chk (>= len 36) k "it is shorter than a header")
             (chk (= (acpi-sum ea len) 0) k "its checksum is wrong")
             (when (and (>= id 0) (/= id +l-dsdt+) (/= id +l-ssdt+) (/= id +l-fadt+))
               (chk (>= len (acpi-layout-size id)) k "it is shorter than its fields (" (host-write-dec len) " bytes)"))
             (cond ((or (= id +l-dsdt+) (= id +l-ssdt+)) (when (>= len 36) (chk-aml k ea len)))
                   ((= id +l-fadt+)
                    (chk (>= len 116) k "it is shorter than ACPI 1.0's 116 bytes")
                    (when (>= len 148)
                      (let ((d (le-read (+ ea 40) 4)) (xd (le-read (+ ea 140) 8))
                            (f (le-read (+ ea 36) 4)) (xf (le-read (+ ea 132) 8)))
                        (declare (type u64 d xd f xf))
                        (chk (or (= d 0) (= xd 0) (= d xd)) k "DSDT and X_DSDT differ")
                        (chk (or (= f 0) (= xf 0) (= f xf)) k "FIRMWARE_CTRL and X_FIRMWARE_CTRL differ")))
                    (when (= *in-mapped* 1)
                      (let ((d (if (and (>= len 148) (/= (le-read (+ ea 140) 8) 0)) (le-read (+ ea 140) 8) (le-read (+ ea 40) 4)))
                            (f (if (and (>= len 140) (/= (le-read (+ ea 132) 8) 0)) (le-read (+ ea 132) 8) (le-read (+ ea 36) 4))))
                        (declare (type u64 d f))
                        (chk-points k d (sig "DSDT") 3)
                        (unless (and (= f 0) (= *in-zero-ok* 0)) (chk-points k f (sig "FACS") 4)))))
                   ((or (= id +l-madt+) (= id +l-srat+)) (chk-subtables k ea len (acpi-layout-size id) 1 0))
                   ((= id +l-mcfg+) (chk-subtables k ea len 44 0 16))
                   ((or (= id +l-rsdt+) (= id +l-xsdt+))
                    (let ((w (if (= id +l-rsdt+) 4 8)))
                      (declare (type u32 w))
                      (chk (= (mod (- len 36) w) 0) k "its entries are not whole")
                      (when (= *in-mapped* 1)
                        (dotimes (j (floor (- len 36) w)) (chk-points k (le-read (+ ea 36 (* j w)) w) 0 2))))))))
      (when (= before *chk-problems*)
        (host-write-string "  ") (if rsdp (host-write-string "RSDP") (put-sig s 4)) (format t ": ok, ~D bytes~%" len))))
  *chk-problems*)
