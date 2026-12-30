;;;; disc.lisp - PS1 disc images over src/lib/cdisc.lisp and the ISO 9660 file system (src/lib/iso.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A PS1 disc is a CD-ROM XA ([ECMA130]; [PSXSPX] "CDROM Disk Format"):
;;;; sectors of 2352 bytes, 75 a second, addressed by absolute FAD/LBA
;;;; (00:02:00 is 150). Track parsing, CHD v3/v4/v5, CUE/BIN and ISO
;;;; reading are provided by src/lib/cdisc.lisp; this file binds PS1's
;;;; Mode 2 default, DISC-* wrappers and ISO-READ / DISC-ROOT onto it.

(in-package :sys.ps1)

(defconstant raw-sector +cdisc-raw-sector+)

(defun disc-track-start (n) (declare (type u32 n)) (cdisc-track-start n))
(defun disc-track-type (n) (declare (type u32 n)) (cdisc-track-type n))
(defun disc-end-lba () *cdisc-end*)

(defun disc-open (i)
  "open command-line argument I: a .chd, a .cue, a raw .bin or a 2048-byte .iso -> 0 or an error"
  (declare (type u32 i))
  (setq *cdisc-default-type* +cdisc-tr-mode2+)
  (cdisc-open-arg i))

(defun disc-read-sector (lba ea)
  "absolute sector LBA, 2352 raw bytes, to guest EA -> its track, 0 when none holds it"
  (declare (type u32 lba ea))
  (cdisc-read-raw lba ea))

(defun disc-read-user (lba ea)
  "the 2048 user bytes of data sector LBA (absolute) to EA -> its track, 0 when absent"
  (declare (type u32 lba ea))
  (cdisc-read-user lba ea)
  nil)

;; the ISO 9660 reader's sectors are the file system's: absolute LBA - 150
(defun iso-read (lba n ea)
  "read N bytes from file-system sector LBA on to EA, whole sectors"
  (declare (type u32 lba n ea))
  (dotimes (i (ceiling n iso-sector))
    (cdisc-read-user (+ lba +cdisc-pregap+ i) (+ ea (* i iso-sector))))
  0)

(defun disc-root ()
  "the primary volume descriptor (file-system sector 16): the root
   directory for iso-lookup -> 0 or an error"
  (setq *iso-buf* (stage-alloc 4096))
  (iso-read 16 iso-sector *iso-buf*)
  (unless (and (= (mem-read 8 *iso-buf*) 1) (bytes= (+ *iso-buf* 1) "CD001"))
    (return-from disc-root fmt-e-format))
  (setq *iso-root-lba* (mem-read 32 (+ *iso-buf* 156 6))
        *iso-root-size* (mem-read 32 (+ *iso-buf* 156 14)))
  0)
