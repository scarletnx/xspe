;;;; romflash.lisp - the flash chips that hold a PC's firmware: identification, erase and program, by the makers' four command sets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parts are a table, *FLASH-PARTS*: a command set, the maker's and the part's identification bytes for a chip
;;;; of 128, 256 and 512 KiB. The bytes and the erase blocks are facts of the parts' datasheets as 86Box's models have
;;;; them ([86BOX] src/mem/intel_flash.c, sst_flash.c, catalyst_flash.c, commit 3434f88). An erase or a program is done
;;;; at once, so a poll of the status finds the chip ready.
;;;;
;;;;   :BOOT    Intel 28F00xBX: a byte anywhere is a command. FFh read, 90h identify, 70h status, 50h clear it, 20h D0h
;;;;            erase a block, 40h or 10h program a byte
;;;;   :PAGE    29EE, W29C: AAh at 5555h, 55h at 2AAAh, then at 5555h 90h identify, F0h read, A0h a page's bytes follow
;;;;            (128 at most), 80h and the two again and 10h erase the chip, 60h identify
;;;;   :SECTOR  39SF, 29F: the same way in; A0h one byte follows, 80h .. 30h at an address erases its sector. AMD's parts
;;;;            decode 11 address lines of the way in (555h, 2AAh)
;;;;   :BULK    28F010, 28F020: a byte anywhere is a command. 00h read, 90h identify, 20h 20h erase the chip, 40h
;;;;            program a byte, A0h and C0h verify, FFh reset
;;;;
;;;; Contents are a block of the staging area (ROMFLASH-ATTACH), changed for the run. INV is 10000h on the boards that
;;;; invert A16: the block at an address is then the other 64 KiB's, and the contents stay as the CPU sees them.

(in-package :dev.storage.romflash)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *flash-sets* '(:boot :page :sector :bulk))
  (defvar *flash-parts*
    ;; name, command set, maker, part at 128, 256, 512 KiB (0: no such part)
    '((:28f00xbx-t  :boot   #x89 #x94 #x7C #x78)
      (:28f00x-mt   :boot   #x89 #x94 #x74 #x70)
      (:29ee010     :page   #xBF #x07 #x10 0)
      (:29ee020     :page   #xBF #x07 #x10 0)
      (:w29c010     :page   #xDA #xC1 #x45 #x46)
      (:w29c020     :page   #xDA #xC1 #x45 #x46)
      (:39sf0x0     :sector #xBF #xB5 #xB6 #xB7)
      (:am29f0x0    :sector #x01 #x20 #xB0 #xA4)
      (:cat28f0x0   :bulk   #x31 #xB4 #xBD 0)
      (:am28f010    :bulk   #x01 #xA7 #x2A 0)))
  (defun flash-part (name)
    "the number of part NAME"
    (or (position name *flash-parts* :key #'first) (error "ROMFLASH: no part ~S" name))))

(defmacro define-flash-table ()
  (let ((l (loop for p in *flash-parts* append (list* (position (second p) *flash-sets*) (cddr p)))))
    `(progn (declaim (type (simple-array u32 (,(length l))) *flash-tab*))
            (defparameter *flash-tab* (make-array ,(length l) :element-type 'u32 :initial-contents ',l)))))
(define-flash-table)

(defconstant +set-boot+ 0)
(defconstant +set-page+ 1)
(defconstant +set-sector+ 2)
(defconstant +set-bulk+ 3)
(defconstant +amd+ 1)

(defstruct (romflash (:conc-name rf-))
  (ea 0 :type u32) (size 0 :type u32) (inv 0 :type u32)
  (kind 0 :type u32) (maker 0 :type u32) (id 0 :type u32)
  (setup 0 :type u32)                   ; :BOOT: where a program or erase command came
  (cmd #xFF :type u32)          ; :BOOT, :BULK: the command reads answer to
  (step 0 :type u32)            ; :PAGE, :SECTOR: how far the way in is; 6 a byte or a page follows
  (id-mode 0 :type u32)
  (status #x80 :type u32)
  (page #xFFFFFFFF :type u32) (left 0 :type u32)
  (writes 0 :type u32))         ; blocks erased and bytes programmed

(defun romflash-writes (f) (declare (type romflash f)) (rf-writes f))

(defun romflash-reset (f)
  (declare (type romflash f))
  (setf (rf-cmd f) (if (= (rf-kind f) +set-bulk+) 0 #xFF) (rf-step f) 0 (rf-id-mode f) 0 (rf-status f) #x80
        (rf-page f) #xFFFFFFFF (rf-left f) 0)
  nil)

(defun romflash-attach (f part ea size inv)
  "F is PART, its contents the SIZE bytes (a power of two) at EA of the staging area"
  (declare (type romflash f) (type u32 part ea size inv))
  (let ((r (* 5 part)))
    (declare (type u32 r))
    (setf (rf-ea f) ea (rf-size f) size (rf-inv f) (logand inv (- size 1))
          (rf-kind f) (aref *flash-tab* r) (rf-maker f) (aref *flash-tab* (+ r 1))
          (rf-id f) (aref *flash-tab* (+ r (cond ((<= size #x20000) 2) ((= size #x40000) 3) (t 4)))) (rf-writes f) 0))
  (romflash-reset f))

(defun romflash-array-p (f)
  "do reads give the contents?"
  (declare (type romflash f))
  (if (or (= (rf-kind f) +set-boot+) (= (rf-kind f) +set-bulk+))
      (= (rf-cmd f) (if (= (rf-kind f) +set-boot+) #xFF 0))
      (and (= (rf-id-mode f) 0) (/= (rf-step f) 7))))

(defun identify (f a)
  (declare (type romflash f) (type u32 a))
  (let ((k (logand a (if (= (rf-maker f) +amd+) #xFF #xFFFF))))
    (declare (type u32 k))
    (cond ((or (= (rf-kind f) +set-boot+) (= (rf-kind f) +set-bulk+)) (if (logbitp 0 a) (rf-id f) (rf-maker f)))
          ((= k 0) (rf-maker f))
          ((= k 1) (rf-id f))
          ;; Winbond's: is the boot block at the bottom, at the top, locked? FEh, it is not
          ((and (= (rf-id f) #x45) (or (= a 2) (= a #x3FFF2))) #xFE)
          (t 0))))

(defun contents (f a) (declare (type romflash f) (type u32 a)) (mem-read 8 (+ (rf-ea f) (logand a (- (rf-size f) 1)))))

(defun romflash-read (f a)
  "the byte at A of the chip"
  (declare (type romflash f) (type u32 a))
  (let ((c (rf-cmd f)) (a (logand a (- (rf-size f) 1))))
    (declare (type u32 c a))
    (cond ((= (rf-kind f) +set-boot+) (case c (#xFF (contents f a)) (#x90 (identify f a)) (t (rf-status f))))
          ((= (rf-kind f) +set-bulk+) (if (or (= c #x90) (= c #x80)) (identify f a) (contents f a)))
          ((= (rf-id-mode f) 1) (identify f a))
          (t (when (= (rf-step f) 7) (setf (rf-step f) 0))      ; a poll: the page is written
             (contents f a)))))

(defun fill-ones (f a n)
  "the N bytes from A of the chip, whose place INV moves"
  (declare (type romflash f) (type u32 a n))
  (dotimes (k n) (mem-write 8 (+ (rf-ea f) (logxor (+ a k) (rf-inv f))) #xFF))
  (setf (rf-writes f) (+ (rf-writes f) 1))
  nil)

(defun top-block (f a)
  "the start and the size (its high half) in 8 KiB of the block of A in a chip with its small blocks at the top"
  (declare (type romflash f) (type u32 a))
  (let* ((size (rf-size f)) (from-top (- size a)) (boot (if (= size #x20000) #x2000 #x4000))
         (small (if (= size #x20000) #x1000 #x2000)))
    (declare (type u32 size from-top boot small))
    (cond ((<= from-top boot) (values (- size boot) boot))
          ((<= from-top (+ boot small)) (values (- size boot small) small))
          ((<= from-top (+ boot small small)) (values (- size boot small small) small))
          (t (let* ((main (if (= (rf-kind f) +set-sector+) #x10000 #x20000)) (b (logand a (- #x100000 main)))
                    (end (min (+ b main) (- size boot small small))))
               (declare (type u32 main b end))
               (values b (- end b)))))))

(defun erase-at (f a)
  (declare (type romflash f) (type u32 a))
  (if (and (= (rf-kind f) +set-sector+) (/= (rf-maker f) +amd+))
      (fill-ones f (logand a #xFFFFF000) #x1000)
      (multiple-value-bind (b n) (top-block f a) (declare (type u32 b n)) (fill-ones f b n)))
  nil)

(defun put (f a v)
  (declare (type romflash f) (type u32 a) (type u8 v))
  (mem-write 8 (+ (rf-ea f) a) v)
  (setf (rf-writes f) (+ (rf-writes f) 1))
  nil)

(defun same-block-p (f a b)
  "are A and B in one erase block?"
  (declare (type romflash f) (type u32 a b))
  (= (multiple-value-bind (x n) (top-block f (logxor a (rf-inv f))) (declare (type u32 x n) (ignore n)) x)
     (multiple-value-bind (x n) (top-block f (logxor b (rf-inv f))) (declare (type u32 x n) (ignore n)) x)))

(defun boot-write (f a v)
  (declare (type romflash f) (type u32 a) (type u8 v))
  (let ((c (rf-cmd f)))
    (declare (type u32 c))
    (cond ((= c #x20)
           (if (and (= v #xD0) (same-block-p f a (rf-setup f)))
               (erase-at f (logxor a (rf-inv f)))
               (setf (rf-status f) #xB0))
           (setf (rf-cmd f) #x70))
          ;; both cycles have the byte's address: a BIOS that writes text over its flash chip programs nothing
          ((or (= c #x40) (= c #x10))
           (when (= a (rf-setup f)) (put f a (wrap 8 (logand v (contents f a)))))
           (setf (rf-cmd f) #x70))
          ((= v #x50) (setf (rf-status f) #x80))
          ;; a byte that is no command leaves the contents readable: BIOSes push onto a stack in the chip
          (t (setf (rf-setup f) a (rf-cmd f) (case v ((#x10 #x20 #x40 #x70 #x90 #xB0 #xD0) v) (t #xFF))))))
  nil)

(defun bulk-write (f a v)
  (declare (type romflash f) (type u32 a) (type u8 v))
  (let ((c (rf-cmd f)))
    (declare (type u32 c))
    (cond ((= c #x20) (when (= v #x20) (fill-ones f 0 (rf-size f))) (setf (rf-cmd f) 0))
          ((= c #x40) (put f a (wrap 8 (logand v (contents f a)))) (setf (rf-cmd f) 0))
          ((= v #xFF) (setf (rf-cmd f) 0))
          (t (setf (rf-cmd f) v))))
  nil)

(defun jedec-command (f a v)
  "the byte after AAh and 55h"
  (declare (type romflash f) (type u32 a) (type u8 v))
  (let ((second (= (rf-step f) 5)))
    (setf (rf-step f) 0)
    (cond (second
           (cond ((= v #x10) (fill-ones f 0 (rf-size f)))
                 ((and (= v #x30) (= (rf-kind f) +set-sector+)) (erase-at f a))
                 ((= v #x60) (setf (rf-id-mode f) 1))))
          ((= v #x80) (setf (rf-step f) 3))
          ((= v #x90) (setf (rf-id-mode f) 1))
          ((= v #xF0) (setf (rf-id-mode f) 0))
          ((= v #xA0) (setf (rf-step f) 6))))
  nil)

(defun jedec-write (f a v)
  (declare (type romflash f) (type u32 a) (type u8 v))
  (let* ((s (rf-step f)) (lines (if (= (rf-maker f) +amd+) #x7FF #x7FFF)) (k (logand a lines)) (page (logand a #xFFFFFF80)))
    (declare (type u32 s lines k page))
    (when (and (= s 7) (/= page (rf-page f))) (setq s 0) (setf (rf-step f) 0))
    (cond ((= s 6)
           (if (= (rf-kind f) +set-page+)
               (progn (fill-ones f page 128) (put f a v) (setf (rf-page f) page (rf-left f) 127 (rf-step f) 7))
               (progn (put f a (wrap 8 (logand v (contents f a)))) (setf (rf-step f) 0))))
          ((= s 7)
           (put f a v)
           (setf (rf-left f) (- (rf-left f) 1))
           (when (= (rf-left f) 0) (setf (rf-step f) 0)))
          ((and (or (= s 0) (= s 3)) (= v #xAA) (= k (logand #x5555 lines))) (setf (rf-step f) (+ s 1)))
          ((and (or (= s 1) (= s 4)) (= v #x55) (= k (logand #x2AAA lines))) (setf (rf-step f) (+ s 1)))
          ((or (and (= s 2) (= k (logand #x5555 lines))) (and (= s 5) (or (= v #x30) (= k (logand #x5555 lines)))))
           (jedec-command f a v))
          (t (when (and (= v #xF0) (= (rf-kind f) +set-sector+)) (setf (rf-id-mode f) 0))
             (setf (rf-step f) 0))))
  nil)

(defun romflash-write (f a v)
  "V written at A of the chip"
  (declare (type romflash f) (type u32 a) (type u8 v))
  (let ((a (logand a (- (rf-size f) 1))) (k (rf-kind f)))
    (declare (type u32 a k))
    (cond ((= k +set-boot+) (boot-write f a v))
          ((= k +set-bulk+) (bulk-write f a v))
          (t (jedec-write f a v))))
  nil)
