;;;; disc.lisp - Dreamcast GD-ROM TOC and ISO9660 boot loader over src/lib/cdisc.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Dreamcast GD-ROM has two density areas:
;;;;   - Single-density area (tracks 1..2): starts at FAD 150 (LBA 0).
;;;;   - High-density area (track 3+): starts at FAD 45150 (LBA 45000).
;;;;     Sector 0 (FAD 45150) is IP.BIN (16 sectors = 32 KiB, loaded to 0x8C008000).
;;;;     Sector 16 (FAD 45166) is the ISO 9660 Primary Volume Descriptor whose root
;;;;     directory holds the boot executable named at IP.BIN+0x60 (typically 1ST_READ.BIN,
;;;;     loaded to 0x8C010000).
;;;;
;;;; Multi-format disc reading (CUE/BIN, GDI, MAME CHD, raw BIN, ISO) is handled by
;;;; src/lib/cdisc.lisp; this file provides GD-ROM TOC formatting and IP.BIN booting.

(in-package :sys.dreamcast)

(declaim (type u32 *dc-disc-buf*))
(defparameter *dc-disc-buf* 0)

(defun dc-disc-scratch ()
  "Return a 2352-byte staging scratch buffer for GD-ROM sector and TOC transfers, or 0."
  (when (or (= *dc-disc-buf* 0) (> (+ *dc-disc-buf* +cdisc-raw-sector+) *stage-top*))
    (setq *dc-disc-buf* (stage-alloc +cdisc-raw-sector+))
    (when (= *dc-disc-buf* 0)
      (say 0 "dreamcast: out of staging space for disc scratch buffer")
      (return-from dc-disc-scratch 0)))
  *dc-disc-buf*)

(defun dc-disc-fill-toc (session dst-ea)
  "Write the 408-byte Dreamcast GD-ROM TOC for SESSION (0=single-density, 1=high-density) to DST-EA."
  (declare (type u32 session dst-ea))
  ;; Fill all 99 track entries with 0xFFFFFFFF (unused)
  (dotimes (i 99)
    (mem-write 32 (+ dst-ea (* i 4)) #xFFFFFFFF :le))
  (let ((first-tr 0) (last-tr 0) (first-ctrl 4) (last-ctrl 4))
    (declare (type u32 first-tr last-tr) (type u8 first-ctrl last-ctrl))
    (loop for tr from 1 to *cdisc-tracks* do
      (let* ((fad (cdisc-track-start tr))
             (ctrl (wrap 8 (cdisc-track-ctrl tr)))
             (in-ses (if (= session 0)
                         (< tr *cdisc-hd-start*)
                         (>= tr *cdisc-hd-start*))))
        (declare (type u32 fad) (type u8 ctrl))
        (when (and in-ses (= (cdisc-track-present-p tr) 1))
          (let ((entry (logior (ash ctrl 28) (ash 1 24) (logand fad #x00FFFFFF))))
            (declare (type u32 entry))
            (mem-write 32 (+ dst-ea (* (- tr 1) 4)) entry :le))
          (when (= first-tr 0)
            (setq first-tr tr first-ctrl ctrl))
          (setq last-tr tr last-ctrl ctrl))))
    (when (= first-tr 0)
      (setq first-tr 1 last-tr 1 first-ctrl 4 last-ctrl 4))
    (let ((leadout (if (= session 0) *cdisc-sd-end* *cdisc-end*)))
      (declare (type u32 leadout))
      ;; Entry 99: first track, Entry 100: last track, Entry 101: lead-out
      (mem-write 32 (+ dst-ea (* 99 4))
                 (logior (ash first-ctrl 28) (ash 1 24) (ash first-tr 16)) :le)
      (mem-write 32 (+ dst-ea (* 100 4))
                 (logior (ash last-ctrl 28) (ash 1 24) (ash last-tr 16)) :le)
      (mem-write 32 (+ dst-ea (* 101 4))
                 (logior (ash last-ctrl 28) (ash 1 24) (logand leadout #x00FFFFFF)) :le)))
  nil)

(defun dc-name-match-iso (rec-name rec-len target target-len)
  "Case-insensitive ISO 9660 filename match (ignoring trailing ;version on REC-NAME)."
  (declare (type u32 rec-name rec-len target target-len))
  (let ((n rec-len))
    (declare (type u32 n))
    (dotimes (i rec-len)
      (when (and (= n rec-len) (= (mem-read 8 (+ rec-name i)) 59)) ; ';'
        (setq n i)))
    (if (/= n target-len)
        0
        (let ((ok 1))
          (declare (type u8 ok))
          (dotimes (i n)
            (let ((a (mem-read 8 (+ rec-name i)))
                  (b (mem-read 8 (+ target i))))
              (declare (type u8 a b))
              (when (and (>= a 97) (<= a 122)) (setq a (- a 32)))
              (when (and (>= b 97) (<= b 122)) (setq b (- b 32)))
              (when (/= a b) (setq ok 0))))
          ok))))

(defun dc-disc-boot-image ()
  "Load IP.BIN to 0x8C008000 and the ISO9660 boot executable (1ST_READ.BIN) to 0x8C010000."
  (let* ((hd-tr (if (> *cdisc-hd-start* 0) *cdisc-hd-start* 1))
         (ip-fad (cdisc-track-start hd-tr))
         (sec (dc-disc-scratch)))
    (declare (type u32 hd-tr ip-fad sec))
    (when (= sec 0) (return-from dc-disc-boot-image fmt-e-space))
    ;; Copy 16 sectors (32 KiB) of IP.BIN to 0x8C008000
    (dotimes (s 16)
      (cdisc-read-user (+ ip-fad s) (+ +ram+ #x8000 (* s +cdisc-user-sector+))))
    ;; Boot filename is 16 bytes at IP.BIN + 0x60, space-padded
    (let ((boot-ea (+ +ram+ #x8060))
          (boot-len 16))
      (declare (type u32 boot-ea boot-len))
      (loop while (and (> boot-len 0)
                       (let ((c (mem-read 8 (+ boot-ea (- boot-len 1)))))
                         (or (= c 32) (= c 0))))
            do (setq boot-len (- boot-len 1)))
      (when (= boot-len 0)
        (say 0 "dreamcast: IP.BIN has no boot filename")
        (return-from dc-disc-boot-image fmt-e-format))
      ;; Read ISO9660 PVD at ip-fad + 16
      (cdisc-read-user (+ ip-fad 16) sec)
      (unless (and (= (mem-read 8 sec) 1) (bytes= (+ sec 1) "CD001"))
        (say 0 "dreamcast: missing ISO 9660 PVD at FAD " (udec (+ ip-fad 16)))
        (return-from dc-disc-boot-image fmt-e-format))
      (let* ((root-lba (mem-read 32 (+ sec 158) :le))
             (root-sz (mem-read 32 (+ sec 166) :le))
             (root-secs (max 1 (floor (+ root-sz 2047) +cdisc-user-sector+)))
             (found-lba 0)
             (found-sz 0))
        (declare (type u32 root-lba root-sz root-secs found-lba found-sz))
        (dotimes (rs root-secs)
          (when (= found-lba 0)
            (cdisc-read-user (+ root-lba +cdisc-pregap+ rs) sec)
            (let ((off 0))
              (declare (type u32 off))
              (loop while (< off +cdisc-user-sector+) do
                (let ((rlen (mem-read 8 (+ sec off))))
                  (declare (type u8 rlen))
                  (if (= rlen 0)
                      (setq off +cdisc-user-sector+)
                      (let ((nlen (mem-read 8 (+ sec off 32))))
                        (declare (type u8 nlen))
                        (when (= (dc-name-match-iso (+ sec off 33) nlen boot-ea boot-len) 1)
                          (setq found-lba (mem-read 32 (+ sec off 2) :le)
                                found-sz (mem-read 32 (+ sec off 10) :le)
                                off +cdisc-user-sector+))
                        (setq off (+ off rlen)))))))))
        (when (= found-lba 0)
          (say 0 "dreamcast: boot file " (text boot-ea boot-len) " not found in ISO root")
          (return-from dc-disc-boot-image fmt-e-format))
        (when (> (+ #x10000 found-sz) +ram-size+)
          (say 0 "dreamcast: boot file too large (" (udec found-sz) " bytes)")
          (return-from dc-disc-boot-image fmt-e-format))
        ;; Stream boot executable into Main RAM at 0x8C010000
        (let ((secs (floor (+ found-sz 2047) +cdisc-user-sector+))
              (done 0))
          (declare (type u32 secs done))
          (dotimes (i secs)
            (cdisc-read-user (+ found-lba +cdisc-pregap+ i) sec)
            (let ((take (min +cdisc-user-sector+ (- found-sz done))))
              (declare (type u32 take))
              (guest-move (+ +ram+ #x10000 done) sec take)
              (setq done (+ done take)))))
        (setq *entry* #x8C010000)
        (say 1 "dreamcast: loaded " (text boot-ea boot-len) " (" (udec found-sz)
             " bytes) from FAD " (udec (+ found-lba +cdisc-pregap+)) " to 8C010000")
        0))))
