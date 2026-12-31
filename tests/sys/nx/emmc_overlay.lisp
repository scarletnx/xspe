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

(defun ov-sd-write (sector v)
  "write the SD card's image block SECTOR (512 bytes all V) straight through the medium -> 512"
  (let ((ea (stage-alloc 512)))
    (ov-put ea v)
    (dev.storage.sdcard::sd-block-write (sdhci-card *sdmmc1*) sector ea))
  512)

;; ---- the overlay's file between runs (--sd-keep, --emmc-keep; src/dev/storage/blk) ----

(defun ov-med (card) (dev.storage.sdcard::sd-med card))

(defun ov-file-p (path)
  "1 when the host file PATH is in the reference store"
  (if (gethash path lib::*ref-host-files*) 1 0))

(defun ov-same-image (path want)
  "1 when the host file PATH is byte for byte the list WANT"
  (let ((v (gethash path lib::*ref-host-files*)))
    (if (and v (= (length v) (length want))
             (loop for b in want for i from 0 always (= b (aref v i))))
        1 0)))

(defun ov-remove (path)
  (host-file-remove (ov-name path) (length path)))

(defun ov-clear-map (base bytes)
  "a new process has an empty wide space: zero the first BYTES map bytes at BASE"
  (dotimes (i bytes)
    (wmem-write 8 (+ base dev.storage.blk::+blk-overlay-map+ i) 0))
  nil)

(defun ov-close-all ()
  "the simulated run ends: close each distinct medium's image and overlay file once (a shared medium is one),
   and the next process's wide space is empty: a block an earlier run wrote is not marked in it"
  (let* ((m1 (ov-med (sdhci-card *sdmmc1*))) (m4 (ov-med (ov-card)))
         (n1 (dev.storage.blk::blk-no m1)) (n4 (dev.storage.blk::blk-no m4)))
    (when (>= n1 0) (dev.storage.blk::blk-close m1))
    (when (and (>= n4 0) (not (= n4 n1))) (dev.storage.blk::blk-close m4)))
  (ov-clear-map +sd-overlay-base+ 8192)
  (ov-clear-map +emmc-overlay-base+ 8192)
  nil)

(defun ov-open (sd sdkeep em emkeep)
  "NX-DISKS-OPEN with CL path strings (NIL for none)"
  (nx-disks-open (if sd (ov-name sd) 0) (if sd (length sd) 0) sdkeep
                 (if em (ov-name em) 0) (if em (length em) 0) emkeep))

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

(defun test-keep-emmc ()
  "a file eMMC with --emmc-keep: its writes go to EM.img.xov, load at the next run, the image stays as it was, and a
   state made with the overlay's file refuses a run whose writes last the run (the mode is part of the disk record)"
  (soc-reset)
  (ov-close-all)
  (let* ((img (ov-sparse 2064 5 (ov-raw #x11) (ov-hole 2047) (ov-raw #x22) (ov-hole 14) (ov-raw #x33)))
         (path "/test/k-emmc.img") (xov "/test/k-emmc.img.xov"))
    (ref-host-file-put path img)
    (ov-open nil 0 path 1)
    (check "keep eMMC is present" (if (sd-present-p (ov-card)) 1 0) 1)
    (check "keep eMMC makes its xov" (ov-file-p xov) 1)
    (ov-up)
    (check "keep eMMC takes a user sector" (ov-write 1 #x6A) 512)
    (check "keep eMMC reads it back" (ov-read 1) '(#x6A #x6A))
    (check "keep eMMC image is untouched" (ov-same-image path img) 1)
    (blk-state-note)
    (check "keep eMMC state agrees" (blk-state-check 0) 0)
    ;; the next run: a new process's empty wide space, the xov still in the host store
    (ov-close-all)
    (ov-open nil 0 path 1)
    (ov-up)
    (check "keep eMMC sector persists" (ov-read 1) '(#x6A #x6A))
    (check "keep eMMC other sector is the image's" (ov-read 0) '(#x22 #x22))
    ;; a run without --emmc-keep: the state's disk mode (an overlay file) differs from this run's (the wide space)
    (ov-close-all)
    (ov-open nil 0 path 0)
    (check "keep eMMC state vs a run-only run is refused" (blk-state-check 0) -4)
    (ov-close-all)
    (ov-remove xov)
    (ov-remove path))
  nil)

(defun test-keep-sd ()
  "the SD card with --sd-keep: its writes go to SD.img.xov and load at the next run"
  (soc-reset)
  (ov-close-all)
  (let* ((img (ov-sparse 64 1 (ov-hole 64))) (path "/test/k-sd.img") (xov "/test/k-sd.img.xov"))
    (ref-host-file-put path img)
    (ov-open path 1 nil 0)
    (check "keep SD is present" (if (sd-present-p (sdhci-card *sdmmc1*)) 1 0) 1)
    (check "keep SD makes its xov" (ov-file-p xov) 1)
    (let ((ea (stage-alloc 512)))
      (ov-put ea #x71)
      (dev.storage.sdcard::sd-block-write (sdhci-card *sdmmc1*) 3 ea))
    (check "keep SD reads the write" (ov-sd-read 3) '(#x71 #x71))
    (ov-close-all)
    (ov-open path 1 nil 0)
    (check "keep SD sector persists" (ov-sd-read 3) '(#x71 #x71))
    (ov-close-all)
    (ov-remove xov)
    (ov-remove path))
  nil)

(defun test-keep-sector ()
  "--emmc @SECTOR shares the SD image's medium: --emmc-keep alone makes the SD image's FILE.xov (never an @ file), and
   the eMMC's user write is the SD medium's block, kept across a new run"
  (soc-reset)
  (ov-close-all)
  (let* ((img (ov-sparse 4096 1 (ov-hole 4096))) (sector #x2000)
         (path "/test/k-sec.img") (xov "/test/k-sec.img.xov") (at "@0x2000"))
    (ref-host-file-put path img)
    (ov-open path 0 at 1)
    (check "sector eMMC is present" (if (sd-present-p (ov-card)) 1 0) 1)
    (check "sector eMMC shares the SD medium"
           (if (= (dev.storage.blk::blk-no (ov-med (ov-card)))
                  (dev.storage.blk::blk-no (ov-med (sdhci-card *sdmmc1*))))
               1 0)
           1)
    (let ((m1 (ov-med (sdhci-card *sdmmc1*))) (m4 (ov-med (ov-card))))
      (check "sector eMMC has the file overlay's data place and scratch"
             (if (and (= (dev.storage.blk::blk-ovdata m4) (dev.storage.blk::blk-ovdata m1))
                      (= (dev.storage.blk::blk-scratch m4) (dev.storage.blk::blk-scratch m1))
                      (> (dev.storage.blk::blk-scratch m4) 0))
                 1 0)
             1))
    (check "sector keep makes the SD image's xov" (ov-file-p xov) 1)
    (check "sector keep makes no file of the @ name" (ov-file-p "@0x2000.xov") 0)
    (ov-up)
    (check "sector eMMC user write" (ov-write 1 #x6B) 512)
    (check "sector write is the SD medium's block"
           (ov-sd-read (+ sector (* 2 dev.storage.sdcard::+mmc-boot-blocks+) 1)) '(#x6B #x6B))
    (ov-close-all)
    (ov-open path 0 at 1)
    (ov-up)
    (check "sector eMMC write persists" (ov-read 1) '(#x6B #x6B))
    (ov-close-all)
    (ov-remove xov)
    (ov-remove path))
  nil)

(defun test-32g ()
  "a 32 GiB image (the console's eMMC size): block numbers and the bit map are 64-bit, and the medium is below the
   128 GiB overlay cap, so it takes the map"
  (soc-reset)
  (ov-close-all)
  (let* ((g32 (* 32 1024 1024 1024)) (sb (floor g32 4096)) (path "/test/g32.img"))
    (ref-host-file-put path (ov-sparse sb 1 (ov-hole sb)))
    (check "32 GiB eMMC opens" (soc-insert-emmc (ov-name path) (length path)) 1)
    (let* ((m (ov-med (ov-card))) (blocks (dev.storage.blk::blk-blocks m))
           (mapb (floor (+ blocks 7) 8)) (last (- blocks 1)))
      (check "32 GiB blocks" blocks #x4000000)
      (check "32 GiB map bytes" mapb #x800000)
      (check "32 GiB last map byte" (ash last -3) #x7FFFFF)
      (check "32 GiB last map bit" (logand last 7) 7)
      (check "32 GiB last block end" (* (+ last 1) 512) #x800000000)
      (check "32 GiB takes the eMMC overlay base" (dev.storage.blk::blk-overlay m) +emmc-overlay-base+))
    (ov-close-all)
    (ov-remove path))
  nil)

(defun test-sd-tail ()
  "an SD image of 32256 sectors rounds to 32768 card blocks: the overlay covers the card's blocks, so a write in the
   rounded tail (sector 32256, past the image's end) keeps its map byte and data across a restart, and the map does not
   overwrite sector 0's data in the overlay file"
  (soc-reset)
  (ov-close-all)
  (let* ((sectors 32256) (sparse-blocks (floor sectors 8)) (path "/test/tail.img") (xov "/test/tail.img.xov")
         (img (ov-sparse sparse-blocks 1 (ov-hole sparse-blocks))))
    (ref-host-file-put path img)
    (ov-open path 1 nil 0)
    (check "tail SD card rounds to 32768 blocks" (sd-blocks (sdhci-card *sdmmc1*)) 32768)
    (check "tail overlay covers the card's blocks"
           (dev.storage.blk::blk-ov-blocks (ov-med (sdhci-card *sdmmc1*))) 32768)
    (check "tail SD xov made" (ov-file-p xov) 1)
    (check "tail sectors 0 and 32256 written" (list (ov-sd-write 0 #xA0) (ov-sd-write sectors #xA1)) '(512 512))
    (ov-close-all)
    (ov-open path 1 nil 0)
    (check "tail sector 0 persists" (ov-sd-read 0) '(#xA0 #xA0))
    (check "tail sector 32256 persists" (ov-sd-read sectors) '(#xA1 #xA1))
    (ov-close-all)
    ;; the file of a medium that covers the image's blocks alone (its header's block count, at byte 24): its data lies
    ;; elsewhere, so it is refused, stays as it is, and the run's writes do not go to it
    (let ((file (gethash xov lib::*ref-host-files*)))
      (setf (aref file 24) (ldb (byte 8 0) sectors) (aref file 25) (ldb (byte 8 8) sectors))
      (let ((was (loop for b across file collect b)))
        (ov-open path 1 nil 0)
        (check "tail xov of another block count is refused"
               (dev.storage.blk::blk-ovf (ov-med (sdhci-card *sdmmc1*))) -1)
        (check "tail image's own sector 0 is read" (ov-sd-read 0) '(0 0))
        (ov-sd-write 0 #xA2)
        (ov-close-all)
        (check "tail refused xov is untouched" (ov-same-image xov was) 1)))
    (ov-remove xov)
    (ov-remove path))
  nil)

(defun test-bad-sector ()
  "an invalid --emmc @SECTOR with --emmc-keep alone opens no SD overlay file: the window is checked before the store"
  (soc-reset)
  (ov-close-all)
  (let* ((path "/test/bad-sec.img") (img (ov-sparse 64 1 (ov-hole 64))) (at "@0x100000"))
    (ref-host-file-put path img)
    (ov-open path 0 at 1)
    (check "bad sector SD card is present" (if (sd-present-p (sdhci-card *sdmmc1*)) 1 0) 1)
    (check "a sector near 2^64 is no window" (soc-emmc-window #xFFFFFFFFFFFFFFFF) 0)
    (check "bad sector makes no SD xov" (ov-file-p "/test/bad-sec.img.xov") 0)
    (check "bad sector makes no file of the @ name" (ov-file-p "@0x100000.xov") 0)
    (ov-close-all)
    (ov-remove path))
  nil)

(test-places)
(test-writes)
(test-state)
(test-size)
(test-keep-emmc)
(test-keep-sd)
(test-keep-sector)
(test-32g)
(test-sd-tail)
(test-bad-sector)
(format t "nx_emmc_overlay: all passed~%")
