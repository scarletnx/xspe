;;;; loader.lisp - a table set for SeaBIOS and OVMF: etc/acpi/tables, etc/acpi/rsdp and the etc/table-loader script.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; QEMU hands its ACPI tables to the firmware as fw_cfg files with a script the firmware runs: the "linker/
;;;; loader" of [QEMU-LOADER]. Each command is 128 bytes, little-endian: a u32 command, then
;;;;   1 ALLOCATE       file[56], align u32, zone u8 (1 HIGH: anywhere; 2 FSEG: the F segment, below 1 MiB)
;;;;   2 ADD_POINTER    dest_file[56], src_file[56], offset u32, size u8: the SIZE-byte value at OFFSET of
;;;;                    DEST_FILE gets SRC_FILE's address added
;;;;   3 ADD_CHECKSUM   file[56], offset u32, start u32, length u32: the byte at OFFSET gets the 8-bit sum of -X
;;;;                    for each byte X of START..START+LENGTH added
;;;;   4 WRITE_POINTER  dest_file[56], src_file[56], dst_offset u32, src_offset u32, size u8: the fw_cfg file
;;;;                    DEST_FILE written at DST_OFFSET with SRC_FILE's address plus SRC_OFFSET
;;;; A file must be allocated once, before any command names it. A file name is at most 56 bytes, NUL-padded
;;;; (FW_CFG_MAX_FILE_PATH, [QEMU-FWCFG]).
;;;;
;;;; FORM-SET builds a set from (acpi-tables [:rsdp ...] TABLE...): every table into etc/acpi/tables (FACS
;;;; 64-aligned, the others 8-aligned), each pointer field that holds (ref "SIG") set to that table's offset in
;;;; the file and named in an ADD_POINTER; an (rsdt) or (xsdt) with no :entries lists every table but the FACS
;;;; and the DSDT; the RSDP (revision 2 when there is an XSDT, else 0, unless an (rsdp ...) form says) into
;;;; etc/acpi/rsdp, pointing at them. Each checksum is right for the files as they are (offsets for addresses)
;;;; and the script's ADD_CHECKSUMs make it right again once the firmware has added the addresses.

(in-package :lib.acpi)

(declaim (type u32 *set-tables* *set-tables-size* *set-rsdp* *set-rsdp-size* *set-loader* *set-loader-size*
               *ld-pos* *ld-end*)
         )
(defparameter *set-tables* 0 "etc/acpi/tables: its address in guest memory")
(defparameter *set-tables-size* 0)
(defparameter *set-rsdp* 0 "etc/acpi/rsdp")
(defparameter *set-rsdp-size* 0)
(defparameter *set-loader* 0 "etc/table-loader")
(defparameter *set-loader-size* 0)
(defparameter *ld-pos* 0)
(defparameter *ld-end* 0)
(declaim (type u32 *set-tn* *set-rn*))
(defparameter *set-tn* 0 "the name etc/acpi/tables in the staging area")
(defparameter *set-rn* 0 "the name etc/acpi/rsdp")

(defconstant +loader-entry+ 128)
(defconstant +loader-name+ 56)
(defconstant +zone-high+ 1)
(defconstant +zone-fseg+ 2)

;;; ---- the script ------------------------------------------------------------------------

(defun loader-begin (ea size)
  "the script at EA, SIZE bytes of room"
  (declare (type u32 ea size))
  (setq *set-loader* ea *ld-pos* ea *ld-end* (+ ea size) *set-loader-size* 0)
  nil)

(defun ld-entry (command)
  "a new zeroed command -> its address, or 0 when the script is full (said)"
  (declare (type u32 command))
  (if (> (+ *ld-pos* +loader-entry+) *ld-end*)
      (progn (format t "acpi: the table-loader script is full~%") (setq *form-bad* 1) 0)
      (let ((ea *ld-pos*))
        (declare (type u32 ea))
        (dotimes (k +loader-entry+) (mem-write 8 (+ ea k) 0))
        (le-write ea 4 command)
        (setq *ld-pos* (+ ea +loader-entry+) *set-loader-size* (- *ld-pos* *set-loader*))
        ea)))

(defun ld-name (at name len)
  "the file name of LEN bytes at NAME in a command's 56-byte field at AT"
  (declare (type u32 at name len))
  (dotimes (k (min len (- +loader-name+ 1))) (mem-write 8 (+ at k) (mem-read 8 (+ name k))))
  nil)

(defun loader-allocate (name len align zone)
  (declare (type u32 name len align zone))
  (let ((e (ld-entry 1)))
    (declare (type u32 e))
    (unless (= e 0) (ld-name (+ e 4) name len) (le-write (+ e 60) 4 align) (mem-write 8 (+ e 64) zone)))
  nil)

(defun loader-add-pointer (dest dlen src slen offset size)
  (declare (type u32 dest dlen src slen offset size))
  (let ((e (ld-entry 2)))
    (declare (type u32 e))
    (unless (= e 0)
      (ld-name (+ e 4) dest dlen) (ld-name (+ e 60) src slen)
      (le-write (+ e 116) 4 offset) (mem-write 8 (+ e 120) size)))
  nil)

(defun loader-add-checksum (name len offset start length)
  (declare (type u32 name len offset start length))
  (let ((e (ld-entry 3)))
    (declare (type u32 e))
    (unless (= e 0)
      (ld-name (+ e 4) name len)
      (le-write (+ e 60) 4 offset) (le-write (+ e 64) 4 start) (le-write (+ e 68) 4 length)))
  nil)

(defun loader-write-pointer (dest dlen src slen dst-offset src-offset size)
  (declare (type u32 dest dlen src slen dst-offset src-offset size))
  (let ((e (ld-entry 4)))
    (declare (type u32 e))
    (unless (= e 0)
      (ld-name (+ e 4) dest dlen) (ld-name (+ e 60) src slen)
      (le-write (+ e 116) 4 dst-offset) (le-write (+ e 120) 4 src-offset) (mem-write 8 (+ e 124) size)))
  nil)

;;; ---- the set's tables and fixups --------------------------------------------------------------

(defconstant +set-max+ 64)
(defconstant +fix-max+ 512)
(declaim (type (simple-array u32 (64)) *st-ea* *st-sig*)
         (type (simple-array u32 (512)) *fx-at* *fx-sig*)
         (type (simple-array u8 (512)) *fx-w*)
         (type u32 *st-count* *fx-count*))
(defparameter *st-ea* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *st-sig* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *fx-at* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *fx-sig* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *fx-w* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *st-count* 0)
(defparameter *fx-count* 0)

(defun set-fixup (ea w sx)
  "the W-byte field at EA is to hold the address of the table whose signature is the string SX -> 0, or -1"
  (declare (type u32 ea w sx))
  (cond ((= *set-active* 0) (sx-fail sx "(ref ...) is for a table in (acpi-tables ...)") -1)
        ((or (= sx 0) (/= (sx-kind sx) +sx-str+) (/= (sx-len sx) 4)) (sx-fail sx "(ref \"SIG\") was expected") -1)
        ((>= *fx-count* +fix-max+) (sx-fail sx "too many pointers") -1)
        (t (setf (aref *fx-at* *fx-count*) ea (aref *fx-w* *fx-count*) w
                 (aref *fx-sig* *fx-count*) (le-read (sx-ea sx) 4))
           (setq *fx-count* (+ *fx-count* 1))
           0)))

(defun set-fix-sig (ea w s)
  "a fixup by signature value S"
  (declare (type u32 ea w s))
  (when (< *fx-count* +fix-max+)
    (setf (aref *fx-at* *fx-count*) ea (aref *fx-w* *fx-count*) w (aref *fx-sig* *fx-count*) s)
    (setq *fx-count* (+ *fx-count* 1)))
  nil)

(defun set-find (s)
  "the address of the set's first table of signature S, or 0"
  (declare (type u32 s))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (k *st-count*) (when (and (= r 0) (= (aref *st-sig* k) s)) (setq r (aref *st-ea* k))))
    r))

(defun set-auto-entries (w)
  "an RSDT's (W 4) or XSDT's (W 8) entries at the cursor: every table of the set but the FACS and the DSDT"
  (declare (type u32 w))
  (dotimes (k *st-count*)
    (let ((s (aref *st-sig* k)))
      (declare (type u32 s))
      (unless (or (= s (sig "FACS")) (= s (sig "DSDT")) (= s (sig "RSDT")) (= s (sig "XSDT")))
        (let ((at *ao-pos*))
          (declare (type u32 at))
          (ao-zero w)
          ;; by the table's own address: two tables of one signature (SSDTs) are both listed
          (when (< *fx-count* +fix-max+)
            (setf (aref *fx-at* *fx-count*) at (aref *fx-w* *fx-count*) w (aref *fx-sig* *fx-count*) (+ k 1)))
          (setq *fx-count* (+ *fx-count* 1))))))
  nil)

(defmacro stage-name (s)
  "the bytes of literal S in the staging area -> their address"
  (let ((ea (gensym "EA")))
    `(let ((,ea (stage-alloc ,(length s))))
       (declare (type u32 ,ea))
       (unless (= ,ea 0) (put-literal ,ea ,s))
       ,ea)))

(defun form-set (top capacity)
  "the forms of list node TOP: one (acpi-tables ...) -> 0, the files in *SET-TABLES*, *SET-RSDP*, *SET-LOADER*
   (and their sizes) in the staging area, etc/acpi/tables CAPACITY bytes at most; -1 when it failed (said)"
  (declare (type u32 top capacity))
  (let* ((sx (sx-first top)) (blob (stage-alloc capacity)) (rsdp (stage-alloc 64)) (ld (stage-alloc 32768))
         (tn (stage-name "etc/acpi/tables")) (rn (stage-name "etc/acpi/rsdp")) (rsdp-form 0) (rsdt-form 0)
         (xsdt-form 0))
    (declare (type u32 sx blob rsdp ld tn rn rsdp-form rsdt-form xsdt-form))
    (setq *form-bad* 0 *st-count* 0 *fx-count* 0 *set-active* 1 *set-tn* tn *set-rn* rn)
    (cond ((or (= blob 0) (= rsdp 0) (= ld 0) (= rn 0))
           (format t "acpi: the staging area is full~%") (setq *form-bad* 1))
          ((not (sx-sym= (sx-head sx) "ACPI-TABLES")) (sx-fail sx "(acpi-tables ...) was expected"))
          (t
           (setq *set-tables* blob *set-rsdp* rsdp)
           (ao-begin blob capacity)
           ;; the tables, then the RSDT and XSDT, which list them
           (let ((e (sx-next (sx-first sx))))
             (declare (type u32 e))
             (loop while (and (/= e 0) (= *form-bad* 0)) do
               (let ((h (sx-head e)))
                 (declare (type u32 h))
                 (cond ((sx-sym= h "RSDP") (setq rsdp-form e))
                       ((sx-sym= h "RSDT") (setq rsdt-form e))
                       ((sx-sym= h "XSDT") (setq xsdt-form e))
                       ((= (sx-kind e) +sx-list+) (set-add-table e))
                       (t (sx-fail e "a table's form was expected"))))
               (setq e (sx-next e))))
           (unless (= rsdt-form 0) (set-add-table rsdt-form))
           (unless (= xsdt-form 0) (set-add-table xsdt-form))
           (setq *set-tables-size* (- *ao-pos* blob))
           ;; the RSDP
           (ao-begin rsdp 64)
           (if (/= rsdp-form 0)
               (form-table rsdp-form)
               (progn (ao-zero (if (= xsdt-form 0) 20 36))
                      (le-write (+ rsdp 9) 6 (sig "XSPE  "))
                      (mem-write 8 (+ rsdp 15) (if (= xsdt-form 0) 0 2))
                      (le-write rsdp 8 (sig "RSD PTR "))
                      (unless (= xsdt-form 0) (le-write (+ rsdp 20) 4 36))
                      (acpi-rsdp-options rsdp)))
           (setq *set-rsdp-size* (- *ao-pos* rsdp))
           (when (and (/= rsdt-form 0) (= (le-read (+ rsdp 16) 4) 0)) (set-fix-sig (+ rsdp 16) 4 (sig "RSDT")))
           (when (and (/= xsdt-form 0) (= *set-rsdp-size* 36) (= (le-read (+ rsdp 24) 8) 0))
             (set-fix-sig (+ rsdp 24) 8 (sig "XSDT")))
           (when (= *ao-full* 1) (format t "acpi: the tables do not fit~%") (setq *form-bad* 1))
           (when (= *form-bad* 0) (set-link tn rn ld))))
    (setq *set-active* 0)
    ;; a dumped set the command line names, over the machine's or in its place (dump.lisp)
    (if (and (= *form-bad* 0) (= (acpi-set-options capacity) 0)) 0 -1)))

(defun set-add-table (e)
  "table form E into the blob, aligned, and noted"
  (declare (type u32 e))
  (ao-align (if (sx-sym= (sx-head e) "FACS") 64 8))
  (let ((ea (form-table e)))
    (declare (type u32 ea))
    (when (and (/= ea 0) (= *ao-full* 0) (< *st-count* +set-max+))
      (setf (aref *st-ea* *st-count*) ea (aref *st-sig* *st-count*) (le-read ea 4))
      (setq *st-count* (+ *st-count* 1))))
  nil)

(defun set-link (tn rn ld)
  "the fixups resolved and the script written: allocations, pointers, then checksums"
  (declare (type u32 tn rn ld))
  (let ((tl 15) (rl 13))
    (declare (type u32 tl rl))
    (loader-begin ld 32768)
    (loader-allocate rn rl 16 +zone-fseg+)
    (loader-allocate tn tl 64 +zone-high+)
    (dotimes (k *fx-count*)
      (let* ((at (aref *fx-at* k)) (w (aref *fx-w* k)) (s (aref *fx-sig* k))
             (target (if (<= s +set-max+) (if (= s 0) 0 (aref *st-ea* (- s 1))) (set-find s)))
             (in-rsdp (and (>= at *set-rsdp*) (< at (+ *set-rsdp* 64)))))
        (declare (type u32 at w s target))
        (if (= target 0)
            (progn (host-write-string "acpi: a pointer names a table the set does not have: ") (put-sig s 4)
                   (host-newline) (setq *form-bad* 1))
            (progn (le-write at w (- target *set-tables*))
                   (if in-rsdp
                       (loader-add-pointer rn rl tn tl (- at *set-rsdp*) w)
                       (loader-add-pointer tn tl tn tl (- at *set-tables*) w))))))
    ;; every checksum again, now that the offsets are in
    (dotimes (k *st-count*)
      (let ((ea (aref *st-ea* k)))
        (declare (type u32 ea))
        (unless (= (aref *st-sig* k) (sig "FACS"))
          (acpi-checksum-set ea (le-read (+ ea 4) 4) 9)
          (loader-add-checksum tn tl (+ (- ea *set-tables*) 9) (- ea *set-tables*) (le-read (+ ea 4) 4)))))
    (acpi-checksum-set *set-rsdp* 20 8)
    (loader-add-checksum rn rl 8 0 20)
    (when (= *set-rsdp-size* 36)
      (acpi-checksum-set *set-rsdp* 36 32)
      (loader-add-checksum rn rl 32 0 36)))
  nil)
