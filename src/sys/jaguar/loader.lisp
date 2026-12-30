;;;; loader.lisp - Atari Jaguar Cartridge ROM (.j64/.rom), DRI/ABS (.abs) & flat 68000 binary loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(defconstant +default-ram-org+ #x00004000)
(defconstant +default-sp+      #x001FE000)
(defconstant +abs-magic+       #x601A)

(declaim (type u32 *jag-entry* *jag-image-kind*))
(defparameter *jag-entry* +default-ram-org+)
(defparameter *jag-image-kind* 0)       ; 1: flat 68000 RAM binary, 2: Cart ROM, 3: DRI/ABS, 4: Boot ROM

(defun load-cart-rom (base size)
  "Load a Jaguar Cartridge ROM image into $800000..$DFFFFF and read entry at +$404."
  (declare (type u32 base size))
  (let ((n (min size +cart-size+)))
    (declare (type u32 n))
    (dotimes (i n)
      (mem-write 8 (+ +cart-base+ i) (mem-read 8 (+ base i))))
    (setq *code-overflow* 1)
    (let ((entry (mem-read 32 (+ base #x404))))
      (declare (type u32 entry))
      (setq *jag-entry* (if (and (>= entry #x00000400) (< entry #x00E00000))
                            entry
                            #x00802000)
            *jag-image-kind* 2))
    fmt-ok))

(defun load-abs (base size)
  "Load an Atari/DRI ABS executable (0x601A header, optional BJL/Jaguar load address) into DRAM."
  (declare (type u32 base size))
  (when (< size 28) (return-from load-abs fmt-e-format))
  (let* ((tsize (mem-read 32 (+ base 2)))
         (dsize (mem-read 32 (+ base 6)))
         (bsize (mem-read 32 (+ base 10)))
         (hdr-org (if (>= size 36) (mem-read 32 (+ base 28)) 0))
         (has-jag-hdr (and (>= size 36) (= (mem-read 32 (+ base 24)) #xFFFFFFFF)
                           (>= hdr-org #x00000400) (< hdr-org +dram-size+)))
         (org (if has-jag-hdr hdr-org +default-ram-org+))
         (off (if has-jag-hdr 36 28))
         (total (+ tsize dsize)))
    (declare (type u32 tsize dsize bsize hdr-org org off total))
    (when (> (+ off total) size) (return-from load-abs fmt-e-format))
    (dotimes (i total)
      (dram-w8 (wrap 32 (+ org i)) (mem-read 8 (+ base off i))))
    (dotimes (i bsize)
      (dram-w8 (wrap 32 (+ org total i)) 0))
    (setq *jag-entry* org *jag-image-kind* 3)
    fmt-ok))

(defun jaguar-load-bytes (base size)
  "Load a Jaguar Cartridge ROM, DRI/ABS executable, or flat 68000 binary from staging BASE."
  (declare (type u32 base size))
  (when (< size 4) (return-from jaguar-load-bytes fmt-e-format))
  (cond
    ;; DRI/ABS executable (magic 601Ah)
    ((and (>= size 28) (= (mem-read 16 base) +abs-magic+))
     (load-abs base size))
    ;; Jaguar Cartridge ROM: header at +$400..+$407 with entry in Cart ROM ($800000-$DFFFFF)
    ((and (>= size #x2000)
          (let ((e (mem-read 32 (+ base #x404))))
            (declare (type u32 e))
            (and (>= e #x00800000) (< e #x00E00000))))
     (load-cart-rom base size))
    ;; Raw flat 68000 binary loaded into DRAM at $004000
    (t
     (let ((n (min size (- +dram-size+ +default-ram-org+))))
       (declare (type u32 n))
       (dotimes (i n)
         (dram-w8 (wrap 32 (+ +default-ram-org+ i)) (mem-read 8 (+ base i)))))
     (setq *jag-entry* +default-ram-org+ *jag-image-kind* 1)
     fmt-ok)))

(defun jaguar-load-file (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ 4 +cart-size+) "jaguar" "the cartridge or binary"
    (jaguar-load-bytes +stage-base+ (wrap 32 size))))

(defun jaguar-load-bootrom (path-arg)
  "Load a 128 KiB Jaguar Boot ROM into $E00000..$E1FFFF."
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ +boot-size+ +boot-size+) "jaguar" "the Boot ROM"
    (dotimes (i +boot-size+)
      (mem-write 8 (+ +boot-base+ i) (mem-read 8 (+ +stage-base+ i))))
    (setq *boot-loaded* 1 *code-overflow* 1)
    fmt-ok))

(defun jaguar-boot ()
  "Initialise 68000 vectors in DRAM (or Boot ROM overlay if Boot ROM boots) and reset CPU."
  (setq *code-overflow* 1)
  (if (and (= *boot-loaded* 1) (= *jag-image-kind* 4))
      (setq *memcon1* (logand *memcon1* #xFFFE)) ; ROMHI=0: mirror $E00000 at $000000
      (progn
        (setq *memcon1* (logior *memcon1* 1))    ; ROMHI=1: DRAM at $000000
        (dram-w32 0 +default-sp+)
        (dram-w32 4 *jag-entry*)))
  (isa.m68k::m68000-reset *cpu*)
  ;; Enable interrupts (IPL=0, Supervisor mode) for direct cart/RAM binaries
  (when (/= *jag-image-kind* 4)
    (setf (m68k-sr *cpu*) #x2000))
  nil)
