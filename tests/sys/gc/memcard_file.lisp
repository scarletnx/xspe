;;;; memcard_file.lisp - EXI memory card raw file persistence, auto-sizing, full-disk retry,
;;;; SRAM flash ID on formatted image load, and save-state card swap (gc_memcard_file).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defvar *t-file* nil)
(defvar *t-new* nil)
(defvar *t-chunks* nil)
(defvar *t-at* 0)
(defvar *t-writes* 0)
(defvar *t-fail-write* nil)

(setf (symbol-function 'lib::host-fs-mkdir) (lambda (p l) (declare (ignore p l)) 0)
      (symbol-function 'lib::host-fs-open)
      (lambda (p l f)
        (declare (ignore p l))
        (if (= f 0)
            (progn (setq *t-at* 0) (if *t-file* 3 -1))
            (progn (setq *t-chunks* nil *t-new* nil) 4)))
      (symbol-function 'lib::host-fs-close)
      (lambda (h)
        (when (= h 4)
          (let ((total 0) (chunks (nreverse *t-chunks*)))
            (dolist (c chunks) (setq total (+ total (length c))))
            (let ((arr (make-array total :element-type '(unsigned-byte 8))) (off 0))
              (dolist (c chunks)
                (dotimes (i (length c)) (setf (aref arr (+ off i)) (aref c i)))
                (setq off (+ off (length c))))
              (setq *t-new* arr *t-chunks* nil))))
        0)
      (symbol-function 'lib::host-fs-size)
      (lambda (h) (declare (ignore h)) (if *t-file* (length *t-file*) -1))
      (symbol-function 'lib::host-fs-read)
      (lambda (h ea n)
        (declare (ignore h))
        (let ((m (min n (- (length *t-file*) *t-at*))))
          (dotimes (i m) (mem-write 8 (+ ea i) (aref *t-file* (+ *t-at* i))))
          (setq *t-at* (+ *t-at* m))
          m))
      (symbol-function 'lib::host-fs-write)
      (lambda (h ea n)
        (declare (ignore h))
        (if *t-fail-write*
            -1
            (let ((c (make-array n :element-type '(unsigned-byte 8))))
              (dotimes (i n) (setf (aref c i) (mem-read 8 (+ ea i))))
              (setq *t-chunks* (cons c *t-chunks*))
              n)))
      (symbol-function 'lib::host-fs-replace)
      (lambda (from flen to tlen)
        (declare (ignore from flen to tlen))
        (setq *t-file* *t-new* *t-new* nil *t-writes* (+ *t-writes* 1))
        0)
      (symbol-function 'lib::host-fs-unlink)
      (lambda (p l) (declare (ignore p l)) (setq *t-new* nil) 0))

(defun make-formatted-card (size &optional (serial-base #x30) (ts-base #x11))
  (let ((arr (make-array size :element-type '(unsigned-byte 8) :initial-element #xFF)))
    (dotimes (i 512) (setf (aref arr i) 0))
    (dotimes (k 12) (setf (aref arr k) (logand (+ serial-base k) #xFF)))
    (dotimes (i 8) (setf (aref arr (+ 12 i)) (logand (+ ts-base (* i #x11)) #xFF)))
    (let ((s 0) (si 0))
      (dotimes (k 254)
        (let ((w (logior (ash (aref arr (* 2 k)) 8) (aref arr (+ (* 2 k) 1)))))
          (setq s (logand (+ s w) #xFFFF)
                si (logand (+ si (logxor w #xFFFF)) #xFFFF))))
      (when (= s #xFFFF) (setq s 0))
      (when (= si #xFFFF) (setq si 0))
      (setf (aref arr #x1FC) (ash s -8) (aref arr #x1FD) (logand s #xFF)
            (aref arr #x1FE) (ash si -8) (aref arr #x1FF) (logand si #xFF)))
    arr))

(gc-reset)
(setq *fmt-verbose* 0)

;; 1. Absent file -> creates blank 2 MiB cardA.raw (all FFh), EXI ID 00000010
(setq *t-file* nil *t-writes* 0)
(let ((r (mc-open 0)))
  (format t "blank: r=~D len=~D id=~8,'0X b0=~2,'0X writes=~D~%"
          r (length *t-file*) (aref *mc-id* 0) (aref *t-file* 0) *t-writes*))

;; 2. Write via EXI PageProgram + flush at field end -> persists across re-open
(gc-write32 #x0C006800 #x80)
(gc-write32 #x0C006810 #xF2000000) (gc-write32 #x0C00680C #x35)
(gc-write32 #x0C006810 #x00000000) (gc-write32 #x0C00680C #x05)
(gc-write32 #x0C006810 #xCAFEBABE) (gc-write32 #x0C00680C #x35)
(gc-write32 #x0C006800 0)
(setq *now* (+ *now* 5000)) (run-events)
(let ((dirty-before (aref *mc-dirty* 0))
      (w-before *t-writes*))
  (mc-flush)
  (let ((dirty-after (aref *mc-dirty* 0))
        (w-after *t-writes*))
    ;; Reset and reopen from persisted file
    (gc-reset)
    (let ((r2 (mc-open 0)))
      (format t "persist: r=~D dirty=~D/~D writes=~D/~D bytes=~2,'0X~2,'0X~2,'0X~2,'0X~%"
              r2 dirty-before dirty-after w-before w-after
              (aref *mc-data* 0) (aref *mc-data* 1) (aref *mc-data* 2) (aref *mc-data* 3)))))

;; 3. Existing 512 KiB and 8 MiB raw cards auto-size to ID 00000004 and 00000040
(dolist (spec '(("512k" 524288) ("8m" 8388608)))
  (gc-reset)
  (setq *t-file* (make-array (second spec) :element-type '(unsigned-byte 8) :initial-element #xAA)
        *t-writes* 0)
  (let ((r (mc-open 0)))
    (format t "size-~A: r=~D sz=~D id=~8,'0X b0=~2,'0X writes=~D~%"
            (first spec) r (aref *mc-size* 0) (aref *mc-id* 0) (aref *mc-data* 0) *t-writes*)))

;; 4. Existing formatted raw card populates SRAM flash_id and valid checksum automatically
(gc-reset)
(setq *t-file* (make-formatted-card #x200000) *t-writes* 0)
(let ((r (mc-open 0)) (sum 0))
  (dotimes (k 12) (setq sum (logand (+ sum (aref *sram* (+ 20 k))) #xFF)))
  (format t "fmt-sram: r=~D valid=~D csum-ok=~A~%"
          r (mc-header-valid-p 0) (if (= (aref *sram* 58) (logxor sum #xFF)) "yes" "no")))

;; 5. Invalid sizes refused (fmt-e-io = -1), files untouched
(dolist (spec '(("empty" 0) ("short" 12345) ("huge" 16777216)))
  (gc-reset)
  (setq *t-file* (make-array (second spec) :element-type '(unsigned-byte 8) :initial-element #x77)
        *t-writes* 0)
  (let ((r (mc-open 0)))
    (format t "bad-~A: r=~D on=~D writes=~D kept=~D~%"
            (first spec) r (aref *mc-on* 0) *t-writes* (length *t-file*))))

;; 6. Full-disk failure retries after 60 fields and succeeds once space returns
(gc-reset)
(setq *t-file* nil *t-writes* 0 *t-fail-write* nil)
(mc-open 0)
(setf (aref *mc-data* 10) #x99 (aref *mc-dirty* 0) 1)
(setq *t-fail-write* t)
(mc-flush)
(let ((d1 (aref *mc-dirty* 0)) (w1 *t-writes*))
  (setq *t-fail-write* nil)
  (dotimes (i 60) (mc-flush))
  (let ((d2 (aref *mc-dirty* 0)) (w2 *t-writes*))
    (mc-flush)
    (let ((d3 (aref *mc-dirty* 0)) (w3 *t-writes*))
      (format t "retry: dirty=~D/~D/~D writes=~D/~D/~D b10=~2,'0X~%"
              d1 d2 d3 w1 w2 w3 (aref *t-file* 10)))))

;; 7. Save-state card swap: note -> change card bytes -> loaded reports swap -> 60 fields re-inserts with EXTINT
(mc-note)
(setf (aref *mc-data* 20) #x55)
(gc-write32 #x0C006800 #x800)            ; clear EXTINT
(let ((chg (mc-loaded 0)))
  (when (= chg 1) (mc-slot-changed 0))
  (let ((on0 (aref *mc-on* 0))
        (ext0 (ldb (byte 1 12) (gc-read32 #x0C006800)))
        (ei0 (ldb (byte 1 11) (gc-read32 #x0C006800))))
    (gc-write32 #x0C006800 #x800)        ; clear EXTINT
    (dotimes (i 59) (mc-field-step))
    (let ((on59 (aref *mc-on* 0)))
      (mc-field-step)
      (let ((on60 (aref *mc-on* 0))
            (ext60 (ldb (byte 1 12) (gc-read32 #x0C006800)))
            (ei60 (ldb (byte 1 11) (gc-read32 #x0C006800))))
        (format t "swap: chg=~D on=~D/~D/~D ext=~D/~D extint=~D/~D~%"
                chg on0 on59 on60 ext0 ext60 ei0 ei60)))))

;; 8. *mc-size* and *mc-id* are run variables; *mc-saved-size* is state-saved
(format t "run-vars: size=~A id=~A saved-size=~A~%"
        (if (member '*mc-size* core::*ctil-state-run*) "yes" "no")
        (if (member '*mc-id* core::*ctil-state-run*) "yes" "no")
        (if (member '*mc-saved-size* core::*ctil-state-run*) "run" "saved"))

;; 9. Blank 2 MiB -> blank 512 KiB save-state swap (identical FFh-padded 8 MiB hash, different size)
(gc-reset)
(setq *t-file* nil *t-writes* 0)
(mc-open 0)                               ; blank 2 MiB
(mc-note)                                 ; saves *mc-saved-size*[0] = 2 MiB & FFh hash
(setq *t-file* (make-array #x080000 :element-type '(unsigned-byte 8) :initial-element #xFF))
(mc-open 0)                               ; swap to blank 512 KiB (leaves *mc-saved-size* intact)
(gc-write32 #x0C006800 #x800)             ; clear EXTINT
(let ((chg (mc-loaded 0)))
  (when (= chg 1) (mc-slot-changed 0))
  (let ((on0 (aref *mc-on* 0))
        (ei0 (ldb (byte 1 11) (gc-read32 #x0C006800))))
    (gc-write32 #x0C006800 #x800)
    (dotimes (i 60) (mc-field-step))
    (format t "swap-size: chg=~D on=~D/~D ei=~D/~D sz=~D~%"
            chg on0 (aref *mc-on* 0) ei0 (ldb (byte 1 11) (gc-read32 #x0C006800)) (aref *mc-size* 0))))

;; 10. Formatted card swap updates SRAM.flash_id and checksum on swap / re-insertion
(gc-reset)
(setq *t-file* (make-formatted-card #x200000 #x30 #x11) *t-writes* 0)
(mc-open 0)
(let ((old-id (make-array 12 :element-type '(unsigned-byte 8)))
      (old-cs (aref *sram* 58)))
  (dotimes (k 12) (setf (aref old-id k) (aref *sram* (+ 20 k))))
  (mc-note)
  ;; Swap to a different formatted card, then restore old SRAM (as save-state load does)
  (setq *t-file* (make-formatted-card #x200000 #x60 #x22))
  (mc-open 0)
  (let ((want-id (make-array 12 :element-type '(unsigned-byte 8)))
        (want-cs (aref *sram* 58)))
    (dotimes (k 12) (setf (aref want-id k) (aref *sram* (+ 20 k))))
    ;; Clobber SRAM back to old state's flash_id before state-load swap handling
    (dotimes (k 12) (setf (aref *sram* (+ 20 k)) (aref old-id k)))
    (setf (aref *sram* 58) old-cs)
    (let ((chg (mc-loaded 0)))
      (when (= chg 1) (mc-slot-changed 0))
      ;; Even if SRAM is clobbered during the 60-field delay, re-insertion refreshes it
      (dotimes (k 12) (setf (aref *sram* (+ 20 k)) (aref old-id k)))
      (setf (aref *sram* 58) old-cs)
      (dotimes (i 60) (mc-field-step))
      (let ((match t) (diff nil) (sum 0))
        (dotimes (k 12)
          (when (/= (aref *sram* (+ 20 k)) (aref want-id k)) (setq match nil))
          (when (/= (aref *sram* (+ 20 k)) (aref old-id k)) (setq diff t))
          (setq sum (logand (+ sum (aref *sram* (+ 20 k))) #xFF)))
        (format t "swap-sram: chg=~D diff=~A match=~A csum-ok=~A~%"
                chg (if diff "yes" "no")
                (if (and match (= (aref *sram* 58) want-cs)) "yes" "no")
                (if (= (aref *sram* 58) (logxor sum #xFF)) "yes" "no"))))))

;; 11. Zero-length DMA write during 0xF2 does not dirty card; OOB guards & transient staging check
(gc-reset)
(setq *t-file* nil *t-writes* 0)
(let ((top0 lib::*stage-top*))
  (mc-open 0)
  (let ((top1 lib::*stage-top*))
    (setf (aref *mc-dirty* 0) 0)
    (gc-write32 #x0C006800 #x80)
    (gc-write32 #x0C006810 #xF2000000) (gc-write32 #x0C00680C #x35)
    (gc-write32 #x0C006810 #x00000000) (gc-write32 #x0C00680C #x05)
    (mc-dma-write 0 0 0)
    (let ((d0 (aref *mc-dirty* 0)) (dw0 (aref *mc-dma-wr* 0)))
      (gc-write32 #x0C006800 0)
      (let ((d1 (aref *mc-dirty* 0))
            (oob-v (mc-header-valid-p 2)))
        (sram-set-card-flash-id 2)
        ;; Exhaust staging: mc-open returns fmt-e-space without writing MEM1[0]
        (mem-write 32 0 #x12345678)
        (let ((saved-top lib::*stage-top*))
          (setq lib::*stage-top* (+ lib::stage-base lib::stage-size))
          (let ((r-oom (mc-open 1)))
            (setq lib::*stage-top* saved-top)
            (format t "guards: top-restored=~A zero-dma=~D/~D/~D oob=~D oom=~D mem0=~8,'0X~%"
                    (if (= top0 top1) "yes" "no") d0 dw0 d1 oob-v r-oom (mem-read 32 0))))))))
