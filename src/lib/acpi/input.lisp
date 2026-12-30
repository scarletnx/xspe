;;;; input.lisp - tables from a file: binary tables, acpidump's text, a memory image (found from its RSDP), a set.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ACPI-INPUT-LOAD finds the tables in the bytes of a file and lists them (their address and length in guest
;;;; memory, and their physical address where the file says it):
;;;;   - acpidump's text ([ACPICA-DUMP]): a line "SIG @ 0xADDRESS", then lines "OFFSET: HH HH ...  text", a
;;;;     table's bytes 16 a line; a blank line ends it
;;;;   - a memory image (a guest's RAM from address 0, as QEMU's pmemsave writes it): the RSDP is found on a
;;;;     16-byte boundary in E0000h-FFFFFh with a valid checksum ([ACPI66] 5.2.5.1), then the RSDT or XSDT, the
;;;;     tables they list, and the FADT's FACS and DSDT
;;;;   - else one or more tables one after another, as acpiasm and `iasl' write them: each by its header's length
;;;;     (an RSDP by its revision)

(in-package :lib.acpi)

(defconstant +in-max+ 256)
(declaim (type (simple-array u32 (256)) *in-ea* *in-len*)
         (type (simple-array u64 (256)) *in-addr*)
         (type u32 *in-count* *in-base*) (type u8 *in-mapped*))
(defparameter *in-ea* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *in-len* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *in-addr* (make-array 256 :element-type 'u64 :initial-element 0)
  "a table's physical address (a memory image's, acpidump's), or its offset in a set's file")
(defparameter *in-count* 0)
(defparameter *in-base* 0 "a memory image's address 0 in guest memory (when *IN-MAPPED*)")
(defparameter *in-mapped* 0 "1 when the tables came from a memory image: their pointers can be followed")
(declaim (type u32 *in-image-size*))
(defparameter *in-image-size* 0)
(declaim (type u8 *in-zero-ok*))
(defparameter *in-zero-ok* 0 "1 for a set: a pointer 0 is the offset of the file's first table, not no table")
(declaim (type u32 *file-size*))
(defparameter *file-size* 0 "the size of the file ACPI-LOAD-FILE read")

(defun in-table-ea (k) (declare (type u32 k)) (aref *in-ea* k))
(defun in-table-len (k) (declare (type u32 k)) (aref *in-len* k))

(defun in-add (ea len addr)
  "a table to the list (once for each address in a memory image) -> 0, or -1 when the list is full"
  (declare (type u32 ea len) (type u64 addr))
  (let ((dup 0))
    (declare (type u8 dup))
    (when (= *in-mapped* 1)
      (dotimes (k *in-count*) (when (= (aref *in-addr* k) addr) (setq dup 1))))
    (cond ((= dup 1) 0)
          ((>= *in-count* +in-max+) (format t "acpi: more than 256 tables~%") -1)
          (t (setf (aref *in-ea* *in-count*) ea (aref *in-len* *in-count*) len (aref *in-addr* *in-count*) addr)
             (setq *in-count* (+ *in-count* 1))
             0))))

(defun rsdp-p (ea)
  "a valid RSDP at EA: its signature and its first 20 bytes' checksum"
  (declare (type u32 ea))
  (and (= (le-read ea 8) (sig "RSD PTR ")) (= (acpi-sum ea 20) 0)))

(defun rsdp-length (ea)
  (declare (type u32 ea))
  (if (>= (mem-read 8 (+ ea 15)) 2) (max 20 (min 36 (le-read (+ ea 20) 4))) 20))

;;; ---- a memory image ---------------------------------------------------------------------

(defun in-mapped-table (addr)
  "the table at physical ADDR of the image, listed -> its length, or 0 when it is not in the image"
  (declare (type u64 addr))
  (if (or (and (= addr 0) (= *in-zero-ok* 0)) (> (+ addr 36) *in-image-size*))
      0
      (let* ((ea (+ *in-base* addr)) (len (le-read (+ ea 4) 4)))
        (declare (type u32 ea len))
        (if (or (< len 8) (> (+ addr len) *in-image-size*))
            0
            (progn (in-add ea len addr) len)))))

(defun in-walk (rsdp addr)
  "from the RSDP at EA RSDP (physical ADDR): the RSDT, the XSDT, what they list, the FADT's FACS and DSDT"
  (declare (type u32 rsdp) (type u64 addr))
  (in-add rsdp (rsdp-length rsdp) addr)
  (dotimes (pass 2)
    (let* ((x (= pass 1))
           (root (if x (if (= (rsdp-length rsdp) 36) (le-read (+ rsdp 24) 8) 0) (le-read (+ rsdp 16) 4)))
           ;; 0: none (an RSDT or XSDT is never a set's first table: FORM-SET puts them last)
           (len (if (= root 0) 0 (in-mapped-table root))) (w (if x 8 4)))
      (declare (type u64 root) (type u32 len w))
      (when (>= len 36)
        (dotimes (k (floor (- len 36) w))
          (let ((a (le-read (+ *in-base* root 36 (* k w)) w)))
            (declare (type u64 a))
            (when (and (> (in-mapped-table a) 0) (= (le-read (+ *in-base* a) 4) (sig "FACP")))
              (let* ((f (+ *in-base* a)) (flen (le-read (+ f 4) 4))
                     (facs (if (and (>= flen 140) (/= (le-read (+ f 132) 8) 0)) (le-read (+ f 132) 8) (le-read (+ f 36) 4)))
                     (dsdt (if (and (>= flen 148) (/= (le-read (+ f 140) 8) 0)) (le-read (+ f 140) 8) (le-read (+ f 40) 4))))
                (declare (type u32 f flen) (type u64 facs dsdt))
                (in-mapped-table facs)
                (in-mapped-table dsdt))))))))
  nil)

(defun in-image (ea len)
  "a memory image: T when it holds an RSDP in E0000h-FFFFFh (the tables listed)"
  (declare (type u32 ea len))
  (if (< len #x100000)
      nil
      (let ((found 0))
        (declare (type u32 found))
        (loop for a from #xE0000 below #x100000 by 16
              do (when (and (= found 0) (rsdp-p (+ ea a))) (setq found a)))
        (if (= found 0)
            nil
            (progn (setq *in-mapped* 1 *in-base* ea *in-image-size* len *in-zero-ok* 0)
                   (in-walk (+ ea found) found)
                   t)))))

(defun acpi-input-set (tables tlen rsdp)
  "a set as FORM-SET makes it: etc/acpi/tables (TLEN bytes at TABLES) as an image at address 0, walked from the
   RSDP at RSDP (whose pointers are offsets in it)"
  (declare (type u32 tables tlen rsdp))
  (setq *in-count* 0 *in-mapped* 1 *in-base* tables *in-image-size* tlen *in-zero-ok* 1)
  ;; the RSDP is in a file of its own: an address of no table in the image
  (in-walk rsdp #xFFFFFFFFFFFFFFFF)
  *in-count*)

;;; ---- acpidump's text ----------------------------------------------------------------------

(defun dump-header-p (ea end)
  "the line at EA is \"XXXX @ 0x\" (or \"RSD PTR @ 0x\")"
  (declare (type u32 ea end))
  (let ((p ea))
    (declare (type u32 p))
    (loop while (and (< p end) (= (mem-read 8 p) 32)) do (setq p (+ p 1)))
    (or (and (< (+ p 9) end) (= (mem-read 8 (+ p 4)) 32) (= (mem-read 8 (+ p 5)) 64) (= (mem-read 8 (+ p 7)) 48))
        (and (< (+ p 12) end) (bytes= p "RSD PTR @ 0")))))

(defun line-end (p end)
  (declare (type u32 p end))
  (let ((q p)) (declare (type u32 q)) (loop while (and (< q end) (/= (mem-read 8 q) 10)) do (setq q (+ q 1))) q))

(defun in-dump-text (ea len out)
  "acpidump's text at EA into binary tables at OUT (LEN bytes of room) -> T when it was that text"
  (declare (type u32 ea len out))
  (let ((p ea) (end (+ ea len)) (o out) (start 0) (in 0) (addr 0) (any 0))
    (declare (type u32 p end o start) (type u8 in any) (type u64 addr))
    (loop while (< p end) do
      (let ((le (line-end p end)))
        (declare (type u32 le))
        (cond ((dump-header-p p le)
               (when (and (= in 1) (> o start)) (in-add start (- o start) addr))
               ;; the address after "0x"
               (let ((q p) (v 0))
                 (declare (type u32 q) (type u64 v))
                 (loop while (and (< q le) (/= (mem-read 8 q) 64)) do (setq q (+ q 1)))
                 (setq q (+ q 4))
                 (loop while (and (< q le) (/= (hex-digit (mem-read 8 q)) 255))
                       do (setq v (wrap 64 (+ (ash v 4) (hex-digit (mem-read 8 q))))) (setq q (+ q 1)))
                 (setq addr v))
               (setq in 1 start o any 1))
              ((= in 1)
               ;; "  OFFSET: HH HH ... HH  text": the hex pairs after the colon, up to two spaces
               (let ((q p))
                 (declare (type u32 q))
                 (loop while (and (< q le) (/= (mem-read 8 q) 58)) do (setq q (+ q 1)))
                 (when (< q le)
                   (setq q (+ q 1))
                   (loop
                     (when (or (>= (+ q 2) le) (/= (mem-read 8 q) 32)) (return nil))
                     (let ((h (hex-digit (mem-read 8 (+ q 1)))) (l (hex-digit (mem-read 8 (+ q 2)))))
                       (declare (type u8 h l))
                       (when (or (= h 255) (= l 255)) (return nil))
                       (when (< o (+ out len)) (mem-write 8 o (logior (ash h 4) l)) (setq o (+ o 1)))
                       (setq q (+ q 3))))))))
        (setq p (+ le 1))))
    (when (and (= in 1) (> o start)) (in-add start (- o start) addr))
    (= any 1)))

;;; ---- the whole ------------------------------------------------------------------------------

(defun in-raw (ea len)
  "tables one after another -> T when every byte was a table's"
  (declare (type u32 ea len))
  (let ((p 0) (ok 1))
    (declare (type u32 p) (type u8 ok))
    (loop while (and (< p len) (= ok 1)) do
      (let ((n (cond ((and (<= (+ p 20) len) (rsdp-p (+ ea p))) (rsdp-length (+ ea p)))
                     ((<= (+ p 8) len) (le-read (+ ea p 4) 4))
                     (t 0))))
        (declare (type u32 n))
        (if (or (< n 8) (> (+ p n) len))
            (setq ok 0)
            (progn (in-add (+ ea p) n p) (setq p (+ p n))))))
    (when (= ok 0)
      (host-write-string "acpi: not a table at offset ") (put-hex p) (format t " of the file~%"))
    (= ok 1)))

(defun acpi-input-load (ea len)
  "the tables of the LEN bytes of a file at EA, added to the list -> 0, or -1 when the file is none of the forms
   (said)"
  (declare (type u32 ea len))
  (cond ((and (>= len 12) (dump-header-p ea (line-end ea (+ ea len))))
         (let ((out (stage-alloc len)))
           (declare (type u32 out))
           (if (and (/= out 0) (in-dump-text ea len out)) 0 -1)))
        ((in-image ea len) 0)
        ((in-raw ea len) 0)
        (t -1)))

(defun acpi-load-file (name len)
  "the host file named by the LEN bytes at NAME read whole into the staging area -> its address (its size in
   *FILE-SIZE*), or 0 when it cannot be read (said)"
  (declare (type u32 name len))
  (let ((h (host-file-open name len)))
    (declare (type s32 h))
    (if (< h 0)
        (progn (host-write-string "acpi: cannot open ") (put-chars name len) (host-newline) 0)
        (let* ((size (host-file-size h)) (ea (if (and (> size 0) (< size #x10000000)) (stage-alloc size) 0)))
          (declare (type s64 size) (type u32 ea))
          (when (and (/= ea 0) (< (host-file-read h 0 ea size) size)) (setq ea 0))
          (host-file-close h)
          (when (= ea 0) (host-write-string "acpi: cannot read ") (put-chars name len) (host-newline))
          (setq *file-size* (if (= ea 0) 0 size))
          ea))))
