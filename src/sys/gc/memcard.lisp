;;;; memcard.lisp - EXI memory cards on channels 0 (Slot A) and 1 (Slot B), device 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/EXI/EXI_DeviceMemoryCard.cpp and .h,
;;;; EXI_Channel.cpp, Sram.cpp and .h, and GCMemcardRaw.cpp. Each slot holds
;;;; a Macronix flash card (chip ID C221h) of 512 KiB, 1 MiB, 2 MiB, 4 MiB
;;;; or 8 MiB (4 to 64 Mbit: EXI device ID size >> 17, 00000004h to 00000040h),
;;;; erased in 8 KiB sectors (F1h) or whole (F4h), programmed in 128-byte
;;;; pages (F2h) and read in 512-byte segments (52h). Completion of an erase
;;;; or page program is deferred by 5000 core cycles (ev-exi0 / ev-exi1),
;;;; clearing BUSY, setting READY and latching EXIINT when enabled (81h).
;;;;
;;;; With --cards, the two slots are the raw images gc/cardA.raw and
;;;; gc/cardB.raw under the platform's file system root (--fs-root), made
;;;; blank (2 MiB, unformatted FFh so a program can format one) when absent,
;;;; auto-sized when an existing .raw card is present, and written back whole
;;;; through a sibling .new file at field end after a change
;;;; (src/lib/savefile.lisp). Without --cards, no card is inserted (EXT 0;
;;;; default, so a run never depends on host files). A save state keeps the
;;;; slots and not the cards' bytes (DEFINE-SLOT-CARDS): after a load, a card
;;;; that differs from the state's stays as its file is and briefly leaves
;;;; the slot (EXTINT) so the program detects the swap.

(in-package :sys.gc)

(defconstant +mc-max-bytes+ #x800000)       ; 8 MiB (64 Mbit, 1019 blocks)
(defconstant +mc-default-bytes+ #x200000)   ; 2 MiB (16 Mbit, 251 blocks)
(defconstant +mc-sector-bytes+ 8192)        ; 8 KiB erase sector
(defconstant +mc-block-bytes+ 512)          ; 512 B immediate read/write wrap boundary
(defconstant +mc-page-bytes+ 128)           ; 128 B page program buffer
(defconstant +mc-cmd-cycles+ 5000)          ; core cycles until erase/program completes
(defconstant +mc-io-chunk+ 65536)           ; 64 KiB staging chunk for host file I/O

(defconstant +mc-status-ready+ #x01)
(defconstant +mc-status-prog-err+ #x08)
(defconstant +mc-status-erase-err+ #x10)
(defconstant +mc-status-sleep+ #x20)
(defconstant +mc-status-unlocked+ #x40)
(defconstant +mc-status-busy+ #x80)
(defconstant +mc-status-init+ #xC1)         ; BUSY | UNLOCKED | READY

(defconstant +mc-flash-id-hi+ #xC2)         ; Macronix flash chip ID C221h
(defconstant +mc-flash-id-lo+ #x21)

(declaim (type (simple-array (unsigned-byte 8) (16777216)) *mc-data*)
         (type (simple-array u8 (2)) *mc-on* *mc-dirty* *mc-status* *mc-cmd* *mc-irq-en* *mc-irq-set* *mc-dma-wr* *mc-unlock*)
         (type (simple-array u32 (2)) *mc-size* *mc-saved-size* *mc-id* *mc-step* *mc-addr*)
         (type (simple-array u8 (256)) *mc-prog-buf*))
(defparameter *mc-data* (make-array 16777216 :element-type '(unsigned-byte 8) :initial-element #xFF))
(defparameter *mc-on* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-dirty* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-size* (make-array 2 :element-type 'u32 :initial-element +mc-default-bytes+))
(defparameter *mc-saved-size* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *mc-id* (make-array 2 :element-type 'u32 :initial-element #x10))
(defparameter *mc-status* (make-array 2 :element-type 'u8 :initial-element +mc-status-init+))
(defparameter *mc-cmd* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-step* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *mc-addr* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *mc-irq-en* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-irq-set* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-dma-wr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-unlock* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mc-prog-buf* (make-array 256 :element-type 'u8 :initial-element #xFF))
(define-run-variables *mc-dirty* *mc-size* *mc-id*)
(define-slot-cards :data *mc-data* :bytes +mc-max-bytes+ :on *mc-on* :has *mc-has* :sum *mc-sum* :wait *mc-wait*
                   :note mc-sum-note :loaded mc-sum-loaded :step mc-step)

(defun mc-note ()
  "a state is about to be saved: record each slot's content hash and card size"
  (mc-sum-note)
  (dotimes (p 2)
    (setf (aref *mc-saved-size* p) (if (= (aref *mc-has* p) 1) (aref *mc-size* p) 0)))
  nil)

(defun mc-loaded (p)
  "a state was loaded -> 1 when slot P's card differs in bytes or size from the state's, 0 when the same"
  (declare (type u32 p))
  (cond ((>= p 2) 0)
        ((= (mc-sum-loaded p) 1) 1)
        ((and (= (aref *mc-has* p) 1) (/= (aref *mc-size* p) (aref *mc-saved-size* p)))
         (setf (aref *mc-on* p) 0
               *mc-wait* 60)
         (say 0 "card: the card in slot " (udec (+ p 1))
              " is not as it was when the state was made: it stays as it is now, and the game finds that it was changed")
         1)
        (t 0)))

(defun mc-present-p (slot)
  "1 when a memory card is present in SLOT (0 = A, 1 = B), 0 otherwise"
  (declare (type u8 slot))
  (if (< slot 2) (aref *mc-on* slot) 0))

(defun mc-valid-size-p (size)
  "1 when SIZE is one of the five standard raw card sizes (512 KiB, 1, 2, 4, 8 MiB)"
  (declare (type s64 size))
  (if (or (= size #x080000) (= size #x100000) (= size #x200000) (= size #x400000) (= size #x800000)) 1 0))

(defun mc-slot-reset (slot)
  "reset the command state of SLOT without changing its bytes or presence"
  (declare (type u8 slot))
  (setf (aref *mc-status* slot) +mc-status-init+
        (aref *mc-cmd* slot) 0
        (aref *mc-step* slot) 0
        (aref *mc-addr* slot) 0
        (aref *mc-irq-en* slot) 0
        (aref *mc-irq-set* slot) 0
        (aref *mc-dma-wr* slot) 0
        (aref *mc-unlock* slot) 0)
  (let ((pb (* (the u32 slot) +mc-page-bytes+)))
    (declare (type u32 pb))
    (dotimes (i +mc-page-bytes+) (setf (aref *mc-prog-buf* (+ pb i)) #xFF)))
  (sched-cancel (+ ev-exi0 slot))
  nil)

(defun mc-reset ()
  "power on: no cards inserted, command states and pending completion events cleared"
  (dotimes (s 2)
    (setf (aref *mc-on* s) 0
          (aref *mc-has* s) 0
          (aref *mc-dirty* s) 0
          (aref *mc-size* s) +mc-default-bytes+
          (aref *mc-saved-size* s) 0
          (aref *mc-id* s) (ash +mc-default-bytes+ -17))
    (mc-slot-reset (wrap 8 s)))
  (setq *mc-wait* 0)
  nil)

(defun mc-set-locked (slot locked)
  "set or clear MC_STATUS_UNLOCKED on SLOT (for testing the unlock challenge)"
  (declare (type u8 slot locked))
  (when (< slot 2)
    (setf (aref *mc-status* slot)
          (if (= locked 1)
              (logandc2 (aref *mc-status* slot) +mc-status-unlocked+)
              (logior (aref *mc-status* slot) +mc-status-unlocked+))
          (aref *mc-unlock* slot) 0))
  nil)

;;; ---- SRAM flash_id helper ([DOLPHIN] Sram.cpp SetCardFlashID) --------------------------------

(defun mc-header-valid-p (slot)
  "1 when SLOT's header block (0000h..01FFh) carries valid additive and inverse 16-bit checksums"
  (declare (type u8 slot))
  (when (>= slot 2) (return-from mc-header-valid-p 0))
  (let* ((base (* (the u32 slot) +mc-max-bytes+))
         (hdr-s (logior (ash (aref *mc-data* (+ base #x1FC)) 8) (aref *mc-data* (+ base #x1FD))))
         (hdr-si (logior (ash (aref *mc-data* (+ base #x1FE)) 8) (aref *mc-data* (+ base #x1FF))))
         (s 0) (si 0))
    (declare (type u32 base hdr-s hdr-si s si))
    (when (and (= hdr-s #xFFFF) (= hdr-si #xFFFF)) (return-from mc-header-valid-p 0))
    (dotimes (k 254)
      (let ((w (logior (ash (aref *mc-data* (+ base (* 2 k))) 8)
                       (aref *mc-data* (+ base (* 2 k) 1)))))
        (declare (type u32 w))
        (setq s (wrap 16 (+ s w))
              si (wrap 16 (+ si (logxor w #xFFFF))))))
    (when (= s #xFFFF) (setq s 0))
    (when (= si #xFFFF) (setq si 0))
    (if (and (= s hdr-s) (= si hdr-si)) 1 0)))

(defun sram-set-card-flash-id (slot)
  "derive SRAM flash_id[SLOT] and flash_id_checksum[SLOT] from a formatted card's header ([DOLPHIN] Sram.cpp)"
  (declare (type u8 slot))
  (when (>= slot 2) (return-from sram-set-card-flash-id nil))
  (let ((base (* (the u32 slot) +mc-max-bytes+))
        (sram-off (+ 20 (* (the u32 slot) 12)))
        (rand 0) (csum 0))
    (declare (type u32 base sram-off) (type u64 rand) (type u8 csum))
    (dotimes (i 8)
      (setq rand (logior (ash rand 8) (aref *mc-data* (+ base 12 i)))))
    (dotimes (k 12)
      (setq rand (ash (wrap 64 (+ (wrap 64 (* rand #x41C64E6D)) #x3039)) -16))
      (let ((v (wrap 8 (- (the u32 (aref *mc-data* (+ base k))) (wrap 32 (logand rand #xFF))))))
        (declare (type u8 v))
        (setf (aref *sram* (+ sram-off k)) v)
        (setq csum (wrap 8 (+ csum v))))
      (setq rand (logand (ash (wrap 64 (+ (wrap 64 (* rand #x41C64E6D)) #x3039)) -16) #x7FFF)))
    (setf (aref *sram* (+ 58 slot)) (logxor csum #xFF)))
  nil)

;;; ---- raw card files (--cards, src/lib/savefile.lisp) -----------------------------------------
;;;; Host file I/O allocates a transient staging slice (0..63 path, 64..127 .new path,
;;;; 256..65791 64 KiB chunk) and restores *stage-top* on return so save-state loads can never
;;;; alias a persistent buffer.

(defun mc-path (buf slot)
  "\"/gc/cardA.raw\" or \"/gc/cardB.raw\" in staging BUF -> its length"
  (declare (type u32 buf) (type u8 slot))
  (let ((n (put-literal buf "/gc/cardA.raw")))
    (mem-write 8 (+ buf 8) (+ 65 slot))
    n))

(defun mc-write-whole (buf slot)
  "write SLOT's card bytes whole through PATH.new and rename over PATH using staging BUF -> 1 on success, 0 on failure"
  (declare (type u32 buf) (type u8 slot))
  (let* ((len (mc-path buf slot))
         (new (+ buf 64)) (nlen (+ len 4))
         (chunk (+ buf 256))
         (base (* (the u32 slot) +mc-max-bytes+))
         (chunks (floor (aref *mc-size* slot) +mc-io-chunk+))
         (r 0))
    (declare (type u32 len new nlen chunk base chunks) (type u8 r))
    (guest-move new buf len)
    (put-literal (+ new len) ".new")
    (let ((h (lib::host-fs-open new nlen #o1101)))     ; write, create, truncate
      (declare (type s32 h))
      (when (>= h 0)
        (let ((ok 1))
          (declare (type u8 ok))
          (dotimes (c chunks)
            (let ((off (* c +mc-io-chunk+)))
              (declare (type u32 off))
              (dotimes (i +mc-io-chunk+)
                (mem-write 8 (+ chunk i) (aref *mc-data* (+ base off i))))
              (unless (= (lib::host-fs-write (wrap 32 h) chunk +mc-io-chunk+) +mc-io-chunk+)
                (setq ok 0)
                (return))))
          (when (and (= (lib::host-fs-close (wrap 32 h)) 0) (= ok 1)
                     (= (lib::host-fs-replace new nlen buf len) 0))
            (setq r 1)))
        (when (= r 0) (lib::host-fs-unlink new nlen))))
    r))

(defun mc-insert (slot size)
  "insert an unformatted blank card of SIZE bytes (0 for default 2 MiB) in SLOT in memory only (no host file)"
  (declare (type u8 slot) (type u32 size))
  (when (>= slot 2) (return-from mc-insert -1))
  (let ((sz (if (= (mc-valid-size-p (the s64 size)) 1) size +mc-default-bytes+))
        (base (* (the u32 slot) +mc-max-bytes+)))
    (declare (type u32 sz base))
    (dotimes (i +mc-max-bytes+) (setf (aref *mc-data* (+ base i)) #xFF))
    (setf (aref *mc-size* slot) sz
          (aref *mc-id* slot) (ash sz -17)
          (aref *mc-has* slot) 0
          (aref *mc-on* slot) 1
          (aref *mc-dirty* slot) 0)
    (mc-slot-reset slot)
    (exi-raise-extint slot))
  0)

(defun mc-eject (slot)
  "eject the card in SLOT, raising EXTINT"
  (declare (type u8 slot))
  (when (< slot 2)
    (setf (aref *mc-on* slot) 0)
    (mc-slot-reset slot)
    (exi-raise-extint slot))
  nil)

(defun mc-open-in (buf slot)
  (declare (type u32 buf) (type u8 slot))
  (put-literal buf "/gc")
  (save-file-mkdir buf 3)
  (let* ((len (mc-path buf slot))
         (h (save-file-open buf len))
         (chunk (+ buf 256))
         (base (* (the u32 slot) +mc-max-bytes+))
         (size +mc-default-bytes+))
    (declare (type u32 len chunk base size) (type s32 h))
    (when (= h -2) (return-from mc-open-in fmt-e-io))
    (dotimes (i +mc-max-bytes+) (setf (aref *mc-data* (+ base i)) #xFF))
    (when (>= h 0)
      (let ((fsize (save-file-size (wrap 32 h))))
        (declare (type s64 fsize))
        (when (= (mc-valid-size-p fsize) 0)
          (say 0 "memcard: " (text buf len) " has " (dec fsize)
               " bytes, not a standard card size (512 KiB, 1, 2, 4 or 8 MiB): nothing is run, the file stays as it is")
          (save-file-close (wrap 32 h))
          (return-from mc-open-in fmt-e-io))
        (setq size (wrap 32 fsize))
        (let ((chunks (floor size +mc-io-chunk+)) (ok 1))
          (declare (type u32 chunks) (type u8 ok))
          (dotimes (c chunks)
            (let ((off (* c +mc-io-chunk+)))
              (declare (type u32 off))
              (unless (= (lib::host-fs-read (wrap 32 h) chunk +mc-io-chunk+) +mc-io-chunk+)
                (setq ok 0)
                (return))
              (dotimes (i +mc-io-chunk+)
                (setf (aref *mc-data* (+ base off i)) (mem-read 8 (+ chunk i))))))
          (save-file-close (wrap 32 h))
          (when (= ok 0)
            (say 0 "memcard: " (text buf len)
                 " is there and cannot be read: nothing is run, the file stays as it is")
            (return-from mc-open-in fmt-e-io)))))
    (setf (aref *mc-size* slot) size
          (aref *mc-id* slot) (ash size -17)
          (aref *mc-has* slot) 1
          (aref *mc-on* slot) 1
          (aref *mc-dirty* slot) 0)
    (mc-slot-reset slot)
    (if (= h -1)
        (setf (aref *mc-dirty* slot) (save-file-tried slot buf len (mc-write-whole buf slot)))
        (when (= (mc-header-valid-p slot) 1) (sram-set-card-flash-id slot)))
    (exi-raise-extint slot))
  0)

(defun mc-open (slot)
  "insert SLOT's card from FS-ROOT/gc/cardA.raw or cardB.raw (made blank 2 MiB when absent) -> 0,
   FMT-E-SPACE when staging is full, or FMT-E-IO when the file cannot be opened/read or has an invalid size"
  (declare (type u8 slot))
  (when (>= slot 2) (return-from mc-open fmt-e-io))
  (let ((top lib::*stage-top*)
        (buf (stage-alloc (+ 256 +mc-io-chunk+))))
    (declare (type u32 top buf))
    (when (= buf 0)
      (setq lib::*stage-top* top)
      (return-from mc-open fmt-e-space))
    (let ((r (mc-open-in buf slot)))
      (declare (type s32 r))
      (setq lib::*stage-top* top)
      r)))

(defun mc-flush ()
  "write changed memory cards back to their raw files at field end or run end"
  (dotimes (slot 2)
    (let ((s (wrap 8 slot)))
      (declare (type u8 s))
      (when (and (= (aref *mc-has* s) 1) (= (aref *mc-dirty* s) 1) (= (save-file-waits s) 0))
        (let ((top lib::*stage-top*)
              (buf (stage-alloc (+ 256 +mc-io-chunk+))))
          (declare (type u32 top buf))
          (when (/= buf 0)
            (let ((len (mc-path buf s)))
              (declare (type u32 len))
              (setf (aref *mc-dirty* s) (save-file-tried s buf len (mc-write-whole buf s)))))
          (setq lib::*stage-top* top)))))
  nil)

(defun mc-slot-changed (slot)
  "called after a save-state load when SLOT's card differs from the state's"
  (declare (type u8 slot))
  (mc-slot-reset slot)
  (when (and (= (aref *mc-has* slot) 1) (= (mc-header-valid-p slot) 1))
    (sram-set-card-flash-id slot))
  (exi-raise-extint slot)
  nil)

(defun mc-field-step ()
  "vertical blank hook: advance save-state card swap delay and notify EXTINT when cards re-enter"
  (let ((was0 (aref *mc-on* 0)) (was1 (aref *mc-on* 1)))
    (declare (type u8 was0 was1))
    (mc-step)
    (when (/= (aref *mc-on* 0) was0)
      (when (and (= (aref *mc-on* 0) 1) (= (mc-header-valid-p 0) 1))
        (sram-set-card-flash-id 0))
      (exi-raise-extint 0))
    (when (/= (aref *mc-on* 1) was1)
      (when (and (= (aref *mc-on* 1) 1) (= (mc-header-valid-p 1) 1))
        (sram-set-card-flash-id 1))
      (exi-raise-extint 1)))
  nil)

;;; ---- card operations & delayed completion ----------------------------------------------------

(defun mc-schedule-done (slot)
  "mark SLOT busy and schedule completion after +MC-CMD-CYCLES+ core cycles"
  (declare (type u8 slot))
  (setf (aref *mc-status* slot)
        (logandc2 (logior (aref *mc-status* slot) +mc-status-busy+) +mc-status-ready+))
  (sched-at (+ ev-exi0 slot) (+ *now* +mc-cmd-cycles+))
  nil)

(defun mc-cmd-done (slot)
  "delayed erase / page program completion: clear BUSY, set READY, latch EXIINT if enabled"
  (declare (type u8 slot))
  (when (= (aref *mc-on* slot) 1)
    (setf (aref *mc-status* slot)
          (logandc2 (logior (aref *mc-status* slot) +mc-status-ready+) +mc-status-busy+)
          (aref *mc-irq-set* slot) 1)
    (when (= (aref *mc-irq-en* slot) 1)
      (exi-raise-exiint slot)))
  nil)

(defun mc-read-at (slot)
  "card byte at SLOT's current address (masked to card size)"
  (declare (type u8 slot))
  (let ((base (* (the u32 slot) +mc-max-bytes+))
        (mask (- (aref *mc-size* slot) 1)))
    (declare (type u32 base mask))
    (aref *mc-data* (+ base (logand (aref *mc-addr* slot) mask)))))

(defun mc-read-next (slot)
  "card byte at SLOT's current address, advancing the address within its 512-byte segment"
  (declare (type u8 slot))
  (let ((b (mc-read-at slot))
        (a (aref *mc-addr* slot)))
    (declare (type u8 b) (type u32 a))
    (setf (aref *mc-addr* slot) (logior (logandc2 a #x1FF) (logand (+ a 1) #x1FF)))
    b))

(defun mc-unlock-step (slot received)
  "if SLOT is locked and received a full ReadArray address, advance the 2-step unlock challenge"
  (declare (type u8 slot) (type u32 received))
  (when (and (= (logand (aref *mc-status* slot) +mc-status-unlocked+) 0) (>= received 4))
    (let ((n (+ (aref *mc-unlock* slot) 1)))
      (declare (type u8 n))
      (if (>= n 2)
          (setf (aref *mc-status* slot) (logior (aref *mc-status* slot) +mc-status-unlocked+)
                (aref *mc-unlock* slot) 0)
          (setf (aref *mc-unlock* slot) n))))
  nil)

(defun mc-set-irq-en (slot on)
  "SetInterrupt (81h): enable or disable EXIINT; if enabling while an interrupt is latched, assert it"
  (declare (type u8 slot on))
  (let ((prev (aref *mc-irq-en* slot)))
    (declare (type u8 prev))
    (setf (aref *mc-irq-en* slot) on)
    (when (and (= prev 0) (= on 1) (= (aref *mc-irq-set* slot) 1))
      (exi-raise-exiint slot)))
  nil)

(defun mc-do-sector-erase (slot)
  "SectorErase (F1h) on CS release: erase the 8 KiB sector to FFh and schedule completion"
  (declare (type u8 slot))
  (let* ((base (* (the u32 slot) +mc-max-bytes+))
         (mask (- (aref *mc-size* slot) 1))
         (sec (logandc2 (logand (aref *mc-addr* slot) mask) #x1FFF)))
    (declare (type u32 base mask sec))
    (dotimes (i +mc-sector-bytes+)
      (setf (aref *mc-data* (+ base sec i)) #xFF))
    (setf (aref *mc-dirty* slot) 1)
    (mc-schedule-done slot))
  nil)

(defun mc-do-page-program (slot imm-count)
  "PageProgram (F2h) on CS release: commit any immediate buffered bytes and schedule completion"
  (declare (type u8 slot) (type u32 imm-count))
  (when (> imm-count 0)
    (let ((base (* (the u32 slot) +mc-max-bytes+))
          (mask (- (aref *mc-size* slot) 1))
          (pb (* (the u32 slot) +mc-page-bytes+))
          (addr (aref *mc-addr* slot)))
      (declare (type u32 base mask pb addr))
      (dotimes (k imm-count)
        (setf (aref *mc-data* (+ base (logand addr mask)))
              (aref *mc-prog-buf* (+ pb (logand k #x7F))))
        (setq addr (logior (logandc2 addr #x1FF) (logand (+ addr 1) #x1FF))))
      (setf (aref *mc-addr* slot) addr
            (aref *mc-dirty* slot) 1)))
  (setf (aref *mc-dma-wr* slot) 0)
  (mc-schedule-done slot)
  nil)

(defun mc-do-chip-erase (slot)
  "ChipErase (F4h) on CS release: erase the entire card to FFh and schedule completion"
  (declare (type u8 slot))
  (let ((base (* (the u32 slot) +mc-max-bytes+))
        (sz (aref *mc-size* slot)))
    (declare (type u32 base sz))
    (dotimes (i sz)
      (setf (aref *mc-data* (+ base i)) #xFF))
    (setf (aref *mc-dirty* slot) 1)
    (mc-schedule-done slot))
  nil)

;;; ---- declarative EXI memory card commands (core/commands.lisp) -------------------------------

(defcommands gc-mc
  :width 8 :with ((slot u8)) :item b
  :word (aref *mc-cmd* slot) :step (aref *mc-step* slot)
  :answers u8 :unknown (#xFF)
  :doc "EXI memory card commands on Slots A and B (device 0), delimited by chip select")

(definsn gc-mc get-id "00000000" (:doc "00h: EXI device ID (80h dummy, then 32-bit big-endian card ID)")
  (:then #x80
         (:times t (ldb (byte 8 (- 24 (* 8 (logand i 3)))) (aref *mc-id* slot))))
  #xFF)

(definsn gc-mc read-array "01010010" (:doc "52h: 4 address bytes, 4 latency bytes, then data wrapping within 512 B")
  (:then ((setf (aref *mc-addr* slot) (ash (the u32 b) 17)) #xFF)
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (ash (the u32 b) 9))) (mc-read-at slot))
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (ash (logand (the u32 b) 3) 7))) (mc-read-at slot))
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (logand (the u32 b) #x7F))) (mc-read-at slot))
         (:times 4 (mc-read-at slot))
         (:times t (mc-read-next slot))
         (:end (mc-unlock-step slot i)))
  #xFF)

(definsn gc-mc set-interrupt "10000001" (:doc "81h: enable/disable EXIINT on erase/program completion")
  (:then ((mc-set-irq-en slot (if (/= b 0) 1 0)) #xFF)
         (:times t #xFF))
  #xFF)

(definsn gc-mc read-status "10000011" (:doc "83h: card status byte")
  (:then (:times t (aref *mc-status* slot)))
  #xFF)

(definsn gc-mc read-id "10000101" (:doc "85h: Macronix flash chip ID (C2h 21h)")
  (:then +mc-flash-id-hi+
         (:times t (if (= (logand i 1) 0) +mc-flash-id-hi+ +mc-flash-id-lo+)))
  #xFF)

(definsn gc-mc wake-up "10000111" (:doc "87h: clear SLEEP, set READY")
  (:then (:times t #xFF))
  (setf (aref *mc-status* slot)
        (logior (logandc2 (aref *mc-status* slot) +mc-status-sleep+) +mc-status-ready+))
  #xFF)

(definsn gc-mc sleep "10001000" (:doc "88h: set SLEEP")
  (:then (:times t #xFF))
  (setf (aref *mc-status* slot) (logior (aref *mc-status* slot) +mc-status-sleep+))
  #xFF)

(definsn gc-mc clear-status "10001001" (:doc "89h: clear error flags and latched interrupt; set READY when not busy")
  (:then (:times t #xFF))
  (let ((st (logandc2 (aref *mc-status* slot) (logior +mc-status-prog-err+ +mc-status-erase-err+))))
    (declare (type u8 st))
    (setf (aref *mc-status* slot)
          (if (= (logand st +mc-status-busy+) 0) (logior st +mc-status-ready+) st)
          (aref *mc-irq-set* slot) 0))
  (exi-update-interrupts)
  #xFF)

(definsn gc-mc sector-erase "11110001" (:doc "F1h: 2 address bytes; erases 8 KiB sector on CS release")
  (:then ((setf (aref *mc-addr* slot) (ash (the u32 b) 17)) #xFF)
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (ash (the u32 b) 9))) #xFF)
         (:times t #xFF)
         (:end (when (>= i 2) (mc-do-sector-erase slot))))
  #xFF)

(definsn gc-mc page-program "11110010" (:doc "F2h: 4 address bytes, then immediate or DMA page data; commits on CS release")
  (:then ((setf (aref *mc-addr* slot) (ash (the u32 b) 17)) #xFF)
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (ash (the u32 b) 9))) #xFF)
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (ash (logand (the u32 b) 3) 7))) #xFF)
         ((setf (aref *mc-addr* slot) (logior (aref *mc-addr* slot) (logand (the u32 b) #x7F))) #xFF)
         (:times t
                 (setf (aref *mc-prog-buf* (+ (* (the u32 slot) +mc-page-bytes+) (logand i #x7F))) b)
                 #xFF)
         (:end (when (and (>= i 4) (or (> i 4) (= (aref *mc-dma-wr* slot) 1)))
                 (mc-do-page-program slot (min (- i 4) +mc-page-bytes+)))))
  (setf (aref *mc-dma-wr* slot) 0)
  #xFF)

(definsn gc-mc chip-erase "11110100" (:doc "F4h: erases entire card on CS release")
  (:then (:times t #xFF)
         (:end (when (>= i 2) (mc-do-chip-erase slot))))
  #xFF)

(define-commands gc-mc :take mc-take :release mc-release)

;;; ---- EXI bus entry points (called from exi.lisp) ---------------------------------------------

(defun mc-set-cs (slot cs)
  "chip-select edge on SLOT (0 = A, 1 = B): 1 begins a command, 0 releases and commits write/erase"
  (declare (type u8 slot cs))
  (when (< slot 2)
    (if (= cs 1)
        (setf (aref *mc-step* slot) 0 (aref *mc-dma-wr* slot) 0)
        (when (= (aref *mc-on* slot) 1) (mc-release slot))))
  nil)

(defun mc-byte (slot in)
  "transfer one immediate byte IN through SLOT's memory card -> returned byte"
  (declare (type u8 slot in))
  (if (and (< slot 2) (= (aref *mc-on* slot) 1))
      (mc-take slot in)
      #xFF))

(defun mc-dma-read (slot mar len)
  "EXI DMA read of LEN bytes from SLOT's memory card into guest RAM at MAR"
  (declare (type u8 slot) (type u32 mar len))
  (if (and (< slot 2) (= (aref *mc-on* slot) 1) (= (aref *mc-cmd* slot) #x52) (>= (aref *mc-step* slot) 9))
      (let ((base (* (the u32 slot) +mc-max-bytes+))
            (mask (- (aref *mc-size* slot) 1))
            (addr (aref *mc-addr* slot)))
        (declare (type u32 base mask addr))
        (dotimes (k len)
          (gc-write8 (+ mar k) (aref *mc-data* (+ base (logand (+ addr k) mask)))))
        (setf (aref *mc-addr* slot) (logand (+ addr len) mask)))
      (dotimes (k len) (gc-write8 (+ mar k) (mc-byte slot 0))))
  nil)

(defun mc-dma-write (slot mar len)
  "EXI DMA write of LEN bytes from guest RAM at MAR into SLOT's memory card"
  (declare (type u8 slot) (type u32 mar len))
  (if (and (< slot 2) (= (aref *mc-on* slot) 1) (= (aref *mc-cmd* slot) #xF2) (>= (aref *mc-step* slot) 5))
      (when (> len 0)
        (let ((base (* (the u32 slot) +mc-max-bytes+))
              (mask (- (aref *mc-size* slot) 1))
              (addr (aref *mc-addr* slot)))
          (declare (type u32 base mask addr))
          (dotimes (k len)
            (setf (aref *mc-data* (+ base (logand (+ addr k) mask))) (gc-read8 (+ mar k))))
          (setf (aref *mc-addr* slot) (logand (+ addr len) mask)
                (aref *mc-dirty* slot) 1
                (aref *mc-dma-wr* slot) 1)))
      (dotimes (k len) (mc-byte slot (gc-read8 (+ mar k)))))
  nil)
