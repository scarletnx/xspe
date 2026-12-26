;;;; nubus.lisp - Macintosh NuBus slot ($F9000000-$FEFFFFFF) and super-slot ($90000000-$EFFFFFFF) decoding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (nubus.cpp, macquadra800.cpp) and [QEMU]
;;;; (hw/nubus/nubus-bus.c, hw/m68k/q800.c facts, no code copied):
;;;;   - Standard NuBus slot space: 16 MiB per slot at $Fs000000-$FsFFFFFF (s = 9..E).
;;;;   - Super-slot space: 256 MiB per slot at $s0000000-$sFFFFFFF (s = 9..E).
;;;;   - Slot 9 ($F9000000-$F9FFFFFF) holds onboard DAFB video VRAM ($F9000000),
;;;;     DAFB control/RAMDAC ($F9800000), and a Slot 9 Declaration ROM Format Block
;;;;     at $F9FFFFEC-$F9FFFFFF (byte lanes $0F, Apple test pattern $5A932BC7).
;;;;   - Probing an empty NuBus slot (A..E on Quadra 800) raises an MC68040 Bus Error
;;;;     (vector 2) when booting a Macintosh ROM (*rom-size* > 0) so the ROM Slot
;;;;     Manager cleanly skips empty slots.

(in-package :sys.mac)

;; Slot 9 NuBus Declaration ROM Format Block (last 20 bytes of slot $F9FFFFEC..$F9FFFFFF):
;;   +$00..$03: directory offset (signed 24-bit)
;;   +$04..$07: ROM length
;;   +$08..$0B: CRC
;;   +$0C:      ROM revision (1)
;;   +$0D:      Apple format (1)
;;   +$0E..$11: test pattern ($5A932BC7)
;;   +$12:      reserved (0)
;;   +$13:      byte lanes ($0F = lane 0 active; top nibble ~low nibble)
(declaim (type (simple-array u8 (20)) *nubus-fmt-blk*))
(defparameter *nubus-fmt-blk*
  (make-array 20 :element-type 'u8 :initial-contents
    '(#x00 #x00 #x00 #x00
      #x00 #x00 #x00 #x14
      #x00 #x00 #x00 #x00
      #x01 #x01
      #x5A #x93 #x2B #xC7
      #x00 #x0F)))

(defun nubus-slot-populated-p (slot)
  "True if NuBus SLOT (9..14) is populated in the active Macintosh model."
  (declare (type u8 slot))
  (and (>= slot 9) (<= slot 14)
       (= slot 9)
       (with-machine-model (mac)
         (feature-case ((:vid-dafb :vid-civic) t) (t nil)))))

(defun nubus-bus-fault (addr write-p)
  "Raise MC68040/68k bus error on empty NuBus slot probe when booting a Macintosh ROM."
  (declare (type u32 addr) (type u8 write-p))
  (when (> *rom-size* 0)
    (setf (m68k-faddr *cpu*) addr
          (m68k-exc *cpu*) (if (= write-p 1) #x102 #x002)))
  nil)

(defun nubus-std-read (off bytes)
  "Read from NuBus standard slot space $F9000000-$FEFFFFFF (off = addr - $F9000000)."
  (declare (type u32 off bytes))
  (let ((slot (+ 9 (logand (ash off -24) #x0F)))
        (soff (logand off #x00FFFFFF)))
    (declare (type u8 slot) (type u32 soff))
    (cond
      ;; Slot 9 Declaration ROM Format Block at $F9FFFFEC..$F9FFFFFF
      ((and (= slot 9) (>= soff #x00FFFFEC))
       (let ((r 0))
         (declare (type u32 r))
         (dotimes (i bytes)
           (let ((idx (- (+ soff i) #x00FFFFEC)))
             (declare (type u32 idx))
             (setq r (wrap 32 (logior (ash r 8)
                                      (if (< idx 20) (aref *nubus-fmt-blk* idx) 0))))))
         r))
      ;; SE/30 Slot E ($FE000000) 64 KiB 1bpp VRAM
      ((and (= slot 14) (< soff #x10000)
            (with-machine-model (mac) (model-has :vid-se30)))
       (let ((r 0))
         (declare (type u32 r))
         (dotimes (i bytes)
           (setq r (wrap 32 (logior (ash r 8) (mem-read 8 (+ +vram+ soff i))))))
         r))
      ;; PowerBook 140/170 LCD VRAM at $FEE08000 (slot E offset $E08000)
      ((and (= slot 14) (>= soff #xE08000) (< soff #xE18000)
            (with-machine-model (mac) (model-has :vid-gsc)))
       (let ((r 0) (vo (- soff #xE08000)))
         (declare (type u32 r vo))
         (dotimes (i bytes)
           (setq r (wrap 32 (logior (ash r 8) (mem-read 8 (+ +vram+ vo i))))))
         r))
      ;; Empty slot -> bus fault during ROM boot
      (t
       (unless (nubus-slot-populated-p slot)
         (nubus-bus-fault (wrap 32 (+ #xF9000000 off)) 0))
       0))))

(defun nubus-std-write (off bytes v)
  "Write to NuBus standard slot space $F9000000-$FEFFFFFF."
  (declare (type u32 off bytes v))
  (let ((slot (+ 9 (logand (ash off -24) #x0F)))
        (soff (logand off #x00FFFFFF)))
    (declare (type u8 slot) (type u32 soff))
    (cond
      ((and (= slot 14) (< soff #x10000)
            (with-machine-model (mac) (model-has :vid-se30)))
       (dotimes (i bytes)
         (mem-write 8 (+ +vram+ soff i) (logand (ash v (- (* 8 (- bytes 1 i)))) #xFF))))
      ((and (= slot 14) (>= soff #xE08000) (< soff #xE18000)
            (with-machine-model (mac) (model-has :vid-gsc)))
       (let ((vo (- soff #xE08000)))
         (declare (type u32 vo))
         (dotimes (i bytes)
           (mem-write 8 (+ +vram+ vo i) (logand (ash v (- (* 8 (- bytes 1 i)))) #xFF)))))
      (t
       (unless (nubus-slot-populated-p slot)
         (nubus-bus-fault (wrap 32 (+ #xF9000000 off)) 1)))))
  nil)

(defun nubus-super-read (off bytes)
  "Read from NuBus super-slot space $90000000-$EFFFFFFF (off = addr - $90000000)."
  (declare (type u32 off bytes) (ignore bytes))
  (let ((slot (+ 9 (logand (ash off -28) #x0F))))
    (declare (type u8 slot))
    (unless (nubus-slot-populated-p slot)
      (nubus-bus-fault (wrap 32 (+ #x90000000 off)) 0))
    0))

(defun nubus-super-write (off bytes v)
  "Write to NuBus super-slot space $90000000-$EFFFFFFF."
  (declare (type u32 off bytes v) (ignore bytes v))
  (let ((slot (+ 9 (logand (ash off -28) #x0F))))
    (declare (type u8 slot))
    (unless (nubus-slot-populated-p slot)
      (nubus-bus-fault (wrap 32 (+ #x90000000 off)) 1)))
  nil)
