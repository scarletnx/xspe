;;;; emmc_overlay.lisp - tests of what is written to --emmc FILE: its own overlay, beside the SD card's, for the run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The images go in as the command line's do (SOC-INSERT-SD, SOC-INSERT-EMMC), and the eMMC is written by its commands.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun ov-le (v n) (loop for i below n collect (ldb (byte 8 (* 8 i)) v)))
(defun ov-raw (v) (append (ov-le #xCAC1 2) (ov-le 0 2) (ov-le 1 4) (ov-le (+ 12 4096) 4) (loop repeat 4096 collect v)))
(defun ov-hole (blocks) (append (ov-le #xCAC3 2) (ov-le 0 2) (ov-le blocks 4) (ov-le 12 4)))
(defun ov-sparse (blocks chunks &rest data)
  "an Android sparse image ([SIMG]) of BLOCKS blocks of 4096 bytes"
  (append (ov-le #xED26FF3A 4) (ov-le 1 2) (ov-le 0 2) (ov-le 28 2) (ov-le 12 2) (ov-le 4096 4) (ov-le blocks 4)
          (ov-le chunks 4) (ov-le 0 4) (apply #'append data)))

(defun ov-name (path)
  (let ((ea (stage-alloc 64)))
    (loop for ch across path for i from 0 do (mem-write 8 (+ ea i) (char-code ch)))
    ea))
(defun ov-insert (path) (soc-insert-emmc (ov-name path) (length path)))

(defun ov-card () (sdhci-card *sdmmc4*))
(defun ov-up ()
  "the eMMC from power on to its transfer state"
  (sd-command (ov-card) 0 0)
  (sd-command (ov-card) 1 #x40FF8080)
  (sd-command (ov-card) 2 0)
  (sd-command (ov-card) 3 (ash 1 16))
  (sd-command (ov-card) 7 (ash 1 16)))

(defun ov-put (ea v) (dotimes (i 512) (mem-write 8 (+ ea i) v)))
(defun ov-get (ea) (list (mem-read 8 ea) (mem-read 8 (+ ea 511))))
(defun ov-write (sector v)
  "CMD24 and the sector's bytes, all V -> the bytes that the eMMC took"
  (let ((ea (stage-alloc 512)))
    (ov-put ea v)
    (sd-command (ov-card) 24 sector)
    (sd-data-write (ov-card) ea)))
(defun ov-read (sector)
  "CMD17 -> the sector's first and last byte"
  (let ((ea (stage-alloc 512)))
    (ov-put ea #xEE)
    (sd-command (ov-card) 17 sector)
    (sd-data-read (ov-card) ea)
    (ov-get ea)))
(defun ov-sd-read (sector)
  (let ((ea (stage-alloc 512)))
    (dev.storage.sdcard::sd-block-read (sdhci-card *sdmmc1*) sector ea)
    (ov-get ea)))

(defun test-places ()
  "each overlay's blocks and its map behind them, in the wide space"
  (flet ((end (base) (+ base dev.storage.blk::+blk-overlay-map+ (ash dev.storage.blk:+blk-overlay-max+ -12))))
    (check "the map lies behind the last block" (<= dev.storage.blk:+blk-overlay-max+ dev.storage.blk::+blk-overlay-map+) t)
    (check "DRAM, the eMMC's overlay, the SD card's and the end of the wide space, in this order"
           (<= (+ +dram+ *dram-size*) +emmc-overlay-base+ (end +emmc-overlay-base+)
               +sd-overlay-base+ (end +sd-overlay-base+) (ash 1 os.horizon:+aspace-bits+))
           t)))

(defun test-writes ()
  "BOOT0 and BOOT1 are 1024 blocks each: BOOT0's first is all 11h, the user area's first 22h and its last, the 16th, 33h"
  (soc-reset)
  (let ((img (ov-sparse 2064 5 (ov-raw #x11) (ov-hole 2047) (ov-raw #x22) (ov-hole 14) (ov-raw #x33)))
        (sd (loop repeat 2048 collect #x44)))
    (ref-host-file-put "/test/emmc.img" img)
    (ref-host-file-put "/test/sd.img" sd)
    (check "both images open" (list (soc-insert-sd (ov-name "/test/sd.img") 12) (ov-insert "/test/emmc.img")) '(1 1))
    (ov-up)
    (check "the user area's 128 sectors" (sd-blocks (ov-card)) 128)
    (check "the eMMC takes a sector" (ov-write 1 #x5A) 512)
    (check "it reads back, between two of the image's" (list (ov-read 0) (ov-read 1) (ov-read 2))
           '((#x22 #x22) (#x5A #x5A) (#x22 #x22)))
    (check "the last sector is taken, the next is past the end" (list (ov-write 127 #x5B) (ov-write 128 #x5C)) '(512 0))
    (check "the end reads back" (list (ov-read 126) (ov-read 127)) '((#x33 #x33) (#x5B #x5B)))
    ;; sector 1 of BOOT0 and of the SD card: the same place in the two overlays
    (sd-command (ov-card) 6 (logior (ash 3 24) (ash 179 16) (ash 1 8)))
    (check "BOOT0's sector 1 is another, and takes its own" (list (ov-read 1) (ov-write 1 #x5D) (ov-read 1))
           '((#x11 #x11) 512 (#x5D #x5D)))
    (check "the SD card's sector 1 is still its image's" (ov-sd-read 1) '(#x44 #x44))
    (let ((ea (stage-alloc 512)))
      (ov-put ea #x77)
      (dev.storage.sdcard::sd-block-write (sdhci-card *sdmmc1*) 1 ea))
    (check "a write to it changes the card alone" (list (ov-sd-read 1) (ov-read 1)) '((#x77 #x77) (#x5D #x5D)))
    (soc-reset)
    (ov-up)
    (check "the machine starts again: what was written stays" (list (ov-read 0) (ov-read 1)) '((#x22 #x22) (#x5A #x5A)))
    (check "the files are as they were"
           (flet ((same (path want)
                    (let ((v (gethash path lib::*ref-host-files*)))
                      (and (= (length v) (length want)) (loop for b in want for i from 0 always (= b (aref v i)))))))
             (list (same "/test/emmc.img" img) (same "/test/sd.img" sd)))
           '(t t))))

(defun test-state ()
  "a state holds what was written and not the image: it goes on with the same one alone"
  (blk-state-note)
  (check "a state of this run's images" (blk-state-check 0) 0)
  (ref-host-file-put "/test/other.img" (ov-sparse 2064 1 (ov-hole 2064)))
  (check "another eMMC of the same size" (ov-insert "/test/other.img") 1)
  (check "the state is refused" (blk-state-check 0) -4))

(defun test-size ()
  "an overlay holds 128 GiB, the boot partitions with them: 2000000h blocks"
  (ref-host-file-put "/test/full.img" (ov-sparse #x2000000 1 (ov-hole #x2000000)))
  (check "an image of 128 GiB" (ov-insert "/test/full.img") 1)
  (ov-up)
  (let ((last (- (sd-blocks (ov-card)) 1)))
    (check "its last sector is written" (list (ov-write last #x5E) (ov-read last)) '(512 (#x5E #x5E)))
    (check "no byte of it fell into the map"
           (wmem-read 8 (+ +emmc-overlay-base+ dev.storage.blk::+blk-overlay-map+)) 2))       ; BOOT0's sector 1
  (ref-host-file-put "/test/over.img" (ov-sparse #x2000001 1 (ov-hole #x2000001)))
  (check "an image of a block more opens" (ov-insert "/test/over.img") 1)
  (ov-up)
  (check "its user area is below 128 GiB, and it takes no write" (list (< (sd-blocks (ov-card)) #x10000000) (ov-write 0 #x5F))
         '(t 0)))

(test-places)
(test-writes)
(test-state)
(test-size)
(format t "nx_emmc_overlay: all passed~%")
