;;;; state.lisp - CDC Cyber 200 / Model 205 architected state, vector descriptors, and bit-addressed memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 256 x 64-bit register file (R0 hardwired 0), 48-bit bit-addressed P and memory
;;;; (big-endian bit 0 = MSB of 64-bit word), 32-bit scalar and 64-bit memory-to-memory
;;;; vector instructions ([C205HR]).

(in-package :isa.cy200)

(defisa cy200 :width 64 :endian :big :state cy200
  :doc "CDC Cyber 200 / Model 205 64-bit scalar and memory-to-memory vector ISA ([C205HR])")

(defstruct (cy200 (:conc-name cy200-) (:predicate cy200-state-p))
  (r (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (p 0 :type (unsigned-byte 64))
  (np 0 :type (unsigned-byte 64))
  (mon 1 :type (unsigned-byte 8))
  (df 0 :type (unsigned-byte 64))
  (ptb 0 :type (unsigned-byte 64))
  (faddr 0 :type (unsigned-byte 64))
  (exc 0 :type (unsigned-byte 8))
  (exc-code 0 :type (unsigned-byte 16)))

;; Exception codes
(defconstant +exc-none+       0)
(defconstant +exc-illegal+    1)
(defconstant +exc-halt+       2)
(defconstant +exc-exchange+   3)
(defconstant +exc-page-fault+ 4)
(defconstant +exc-prot-fault+ 5)
(defconstant +exc-div-zero+   6)
(defconstant +exc-vec-bound+  7)

;; Vector modifier byte (g) flags
(defconstant +vg-half+      #x01) ; 1 = 32-bit halfword elements, 0 = 64-bit fullword elements
(defconstant +vg-mask+      #x02) ; 1 = control-vector bit-masking enabled
(defconstant +vg-mask-zero+ #x04) ; 1 = store when control bit is 0 (default: store when 1)
(defconstant +vg-bcast-a+   #x08) ; 1 = broadcast scalar R[a] instead of vector A
(defconstant +vg-bcast-b+   #x10) ; 1 = broadcast scalar R[b] instead of vector B

(defexceptions cy200 :place (cy200-exc cpu)
  :kinds ((:illegal +exc-illegal+)
          (:halt +exc-halt+)
          (:exchange +exc-exchange+)
          (:page-fault +exc-page-fault+)
          (:prot-fault +exc-prot-fault+)
          (:div-zero +exc-div-zero+)
          (:vec-bound +exc-vec-bound+)))

(defregs cy200
  (r :count 256 :width 64 :zero 0 :role :gpr :slot cy200-r))

(defcontrol cy200 :pc (cy200-p cpu) :npc (cy200-np cpu)
  :delay 0 :addr-width 48 :storage 64 :insn-bytes :variable :rel-base :pc)

(defmem cy200 :order :be :addr-width 32)

;;; ---- 64-bit Vector Descriptor helpers -------------------------------------
;;; Descriptor format: bits 63..48 = 16-bit element count (L), bits 47..0 = 48-bit base bit address (B).

(defmacro cy200-desc-len (desc)
  `(bit-field ,desc 48 16))

(defmacro cy200-desc-base (desc)
  `(wrap 48 ,desc))

(defun cy200-make-desc (len base-bit-addr)
  "Construct 64-bit Cyber 205 vector descriptor (LEN in bits 63..48, 48-bit BASE-BIT-ADDR in bits 47..0)."
  (declare (type (unsigned-byte 16) len) (type (unsigned-byte 64) base-bit-addr))
  (logior (ash (wrap 16 len) 48) (wrap 48 base-bit-addr)))

;;; ---- Bit-addressed memory abstraction (flat vs paged virtual memory) ------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cy200-vmem-bus* nil))

(defmacro cy200-load-b8 (byte-addr)
  (if *cy200-vmem-bus*
      `(cy200-vmem-read8 cpu ,byte-addr)
      `(with-isa (cy200) (mem 8 (wrap 32 ,byte-addr)))))

(defmacro cy200-store-b8 (byte-addr val)
  (if *cy200-vmem-bus*
      `(cy200-vmem-write8 cpu ,byte-addr ,val)
      `(with-isa (cy200) (set-mem 8 (wrap 32 ,byte-addr) ,val))))

(defmacro cy200-load-b32 (byte-addr)
  (if *cy200-vmem-bus*
      `(cy200-vmem-read32 cpu ,byte-addr)
      `(with-isa (cy200) (mem 32 (wrap 32 ,byte-addr)))))

(defmacro cy200-store-b32 (byte-addr val)
  (if *cy200-vmem-bus*
      `(cy200-vmem-write32 cpu ,byte-addr ,val)
      `(with-isa (cy200) (set-mem 32 (wrap 32 ,byte-addr) ,val))))

(defmacro cy200-load-b64 (byte-addr)
  (if *cy200-vmem-bus*
      `(cy200-vmem-read64 cpu ,byte-addr)
      `(with-isa (cy200) (mem 64 (wrap 32 ,byte-addr)))))

(defmacro cy200-store-b64 (byte-addr val)
  (if *cy200-vmem-bus*
      `(cy200-vmem-write64 cpu ,byte-addr ,val)
      `(with-isa (cy200) (set-mem 64 (wrap 32 ,byte-addr) ,val))))

(defun cy200-read-byte (cpu bit-addr)
  "Read 8-bit byte at bit address BIT-ADDR (byte index = bit-addr >> 3)."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (ignorable cpu))
  (cy200-load-b8 (ash (wrap 48 bit-addr) -3)))

(defun cy200-write-byte (cpu bit-addr val)
  "Write 8-bit byte VAL at bit address BIT-ADDR."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (type (unsigned-byte 8) val) (ignorable cpu))
  (cy200-store-b8 (ash (wrap 48 bit-addr) -3) val)
  nil)

(defun cy200-read-32 (cpu bit-addr)
  "Read 32-bit big-endian halfword at 32-bit-aligned BIT-ADDR."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (ignorable cpu))
  (cy200-load-b32 (logand (ash (wrap 48 bit-addr) -3) #xFFFFFFFFFFFC)))

(defun cy200-write-32 (cpu bit-addr val)
  "Write 32-bit big-endian halfword VAL at 32-bit-aligned BIT-ADDR."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (type (unsigned-byte 32) val) (ignorable cpu))
  (cy200-store-b32 (logand (ash (wrap 48 bit-addr) -3) #xFFFFFFFFFFFC) val)
  nil)

(defun cy200-read-64 (cpu bit-addr)
  "Read 64-bit big-endian full word at 64-bit-aligned BIT-ADDR."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (ignorable cpu))
  (cy200-load-b64 (logand (ash (wrap 48 bit-addr) -3) #xFFFFFFFFFFF8)))

(defun cy200-write-64 (cpu bit-addr val)
  "Write 64-bit big-endian full word VAL at 64-bit-aligned BIT-ADDR."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (type (unsigned-byte 64) val) (ignorable cpu))
  (cy200-store-b64 (logand (ash (wrap 48 bit-addr) -3) #xFFFFFFFFFFF8) val)
  nil)

(defun cy200-read-bit (cpu bit-addr)
  "Read single bit (0 or 1) at big-endian bit address BIT-ADDR (bit 0 = MSB of byte 0)."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr))
  (let* ((ba (ash (wrap 48 bit-addr) -3))
         (bi (- 7 (logand bit-addr 7)))
         (b (cy200-load-b8 ba)))
    (declare (type (unsigned-byte 64) ba) (type (unsigned-byte 8) bi b))
    (if (= (cy200-exc cpu) 0) (bit-at b bi) 0)))

(defun cy200-write-bit (cpu bit-addr bitval)
  "Write single bit (BITVAL & 1) at big-endian bit address BIT-ADDR (bit 0 = MSB of byte 0)."
  (declare (type cy200 cpu) (type (unsigned-byte 64) bit-addr) (type (unsigned-byte 8) bitval))
  (let* ((ba (ash (wrap 48 bit-addr) -3))
         (bi (- 7 (logand bit-addr 7)))
         (b (cy200-load-b8 ba)))
    (declare (type (unsigned-byte 64) ba) (type (unsigned-byte 8) bi b))
    (when (= (cy200-exc cpu) 0)
      (let* ((mask (ash 1 bi))
             (nb (if (/= (logand bitval 1) 0)
                     (logior b mask)
                     (logand b (logxor #xFF mask)))))
        (declare (type (unsigned-byte 8) mask nb))
        (cy200-store-b8 ba nb))))
  nil)
