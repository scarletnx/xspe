;;;; ide.lisp - PC primary/secondary ATA IDE channels (src/dev/storage/ata) and disk shorthands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Primary channel 1F0h-1F7h / 3F6h (IRQ 14), secondary channel 170h-177h / 376h (IRQ 15),
;;;; plus PIIX3 Bus Master IDE BAR4 ([PIIX3] 3.5, [ATA6]).

(in-package :sys.pc)

(defconstant +no-arg+ #xFFFFFFFF)
(defconstant +overlay-span-bits+ 38)

(declaim (type (simple-array u32 (4)) *opt-hd* *opt-hd-rw*)
         (type u32 *opt-cdrom* *ide-opened* *ide-lines*)
         (type dev.storage.ata:ata *ata0* *ata1*))
(defparameter *opt-hd* (make-array 4 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *opt-hd-rw* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *opt-cdrom* #xFFFFFFFF)
(defparameter *ide-opened* 0)
(defparameter *ide-lines* 0)
(defparameter *ata0* (dev.storage.ata:make-ata))
(defparameter *ata1* (dev.storage.ata:make-ata))

(defun ide-chan (ch) (declare (type u32 ch)) (if (= ch 0) *ata0* *ata1*))

(defun wide-reserve ()
  "Reserve sparse wide address space for RAM, code-page versions, and disk overlays."
  (let ((top 0))
    (declare (type u32 top))
    (dotimes (k 4) (unless (= (aref *opt-hd* k) +no-arg+) (setq top (+ k 1))))
    (host-wmem-reserve (max +wide-bits-min+ (+ +overlay-span-bits+ (integer-length (+ top 1))))))
  nil)

(defun ide-open-disk (k)
  (declare (type u32 k))
  (let* ((c (ide-chan (ash k -1)))
         (u (logand k 1))
         (p (stage-alloc 4096))
         (letter (+ p 4000))
         (n (host-arg (aref *opt-hd* k) p 4000)))
    (declare (type u32 u p letter) (type (signed-byte 32) n))
    (mem-write 8 letter (+ 97 k))
    (if (or (<= n 0) (= (dev.storage.ata:ata-set-disk c u p (wrap 32 n)) 0))
        (say 0 "pc: --hd" (text letter 1) "'s image " (text p (max n 0)) " cannot be opened: no disk there")
        (progn
          (dev.storage.ata:ata-set-overlay c u (ash (+ k 1) +overlay-span-bits+))
          (dev.storage.ata:ata-store c u k p (wrap 32 n) (aref *opt-hd-rw* k))
          (say 1 "pc: --hd" (text letter 1) " on IDE channel " (udec (ash k -1)) " unit " (udec u)))))
  nil)

(defun ide-open ()
  (dotimes (k 4) (unless (= (aref *opt-hd* k) +no-arg+) (ide-open-disk k)))
  (dev.storage.blk:blk-commit-check)
  (unless (= *opt-cdrom* +no-arg+)
    (let* ((p (stage-alloc 4096))
           (n (host-arg *opt-cdrom* p 4096)))
      (declare (type u32 p) (type (signed-byte 32) n))
      (if (or (<= n 0) (= (dev.storage.ata:ata-set-drive *ata1* 0 p (wrap 32 n)) 0))
          (say 0 "pc: the CD-ROM image cannot be opened: the drive has no disc")
          (say 1 "pc: CD-ROM attached as secondary IDE master"))))
  nil)

(defun ide-reset ()
  (when (= *ide-opened* 0)
    (setq *ide-opened* 1)
    (ide-open))
  (dev.storage.ata:ata-reset *ata0*)
  (dev.storage.ata:ata-reset *ata1*)
  (setq *ide-lines* 0)
  nil)

(defun ide-sync ()
  (let ((l (logior (dev.storage.ata:ata-line *ata0*) (ash (dev.storage.ata:ata-line *ata1*) 1))))
    (declare (type u32 l))
    (unless (= l *ide-lines*)
      (unless (= (logand (logxor l *ide-lines*) 1) 0) (pc-isa-irq 14 (logand l 1)))
      (unless (= (logand (logxor l *ide-lines*) 2) 0) (pc-isa-irq 15 (ash l -1)))
      (setq *ide-lines* l)))
  nil)

(defun ide-reg (port)
  "Decode PORT to (channel << 4 | ata-reg), or #xFF when not a decoded legacy IDE port."
  (declare (type u32 port))
  (let ((ch (cond ((or (and (>= port #x1F0) (<= port #x1F7)) (= port #x3F6)) 0)
                  ((or (and (>= port #x170) (<= port #x177)) (= port #x376)) 1)
                  (t 2))))
    (declare (type u32 ch))
    (cond ((= ch 2) #xFF)
          ((not (ide-decode-p ch)) #xFF)
          ((>= port #x376) (logior (ash ch 4) 8))
          (t (logior (ash ch 4) (logand port 7))))))

(defun ide-port-read (r size)
  (declare (type u32 r size))
  (prog1 (dev.storage.ata:ata-read (ide-chan (ash r -4)) (logand r 15) size)
    (ide-sync)))

(defun ide-port-write (r size v)
  (declare (type u32 r size v))
  (dev.storage.ata:ata-write (ide-chan (ash r -4)) (logand r 15) size v)
  (ide-sync)
  nil)

(defun ide-bm-read (off size)
  (declare (type u32 off size))
  (dev.storage.ata:ata-bm-read (ide-chan (ash off -3)) (logand off 7) size))

(defun ide-bm-write (off size v)
  (declare (type u32 off size v))
  (dev.storage.ata:ata-bm-write (ide-chan (ash off -3)) (logand off 7) size v)
  (ide-sync)
  nil)
