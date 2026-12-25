;;;; cart.lisp - Mattel Intellivision .int/.bin/.rom (Intellicart/CC3) and EXEC/GROM/ECS loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports:
;;;;   - Standard Intellivision .int / .bin images (16-bit big-endian words mapped into
;;;;     standard segments 5000h-6FFFh, D000h-DFFFh, F000h-FFFFh, 9000h-BFFFh);
;;;;   - Intellicart / Cuttle Cart 3 (.rom) format (magic A8h/41h/61h, N / ~N segment count,
;;;;     256-word segment mapping, CRC-16 fields, and 2 KiW READ/WRITE/NARROW/BANKSWITCH
;;;;     attribute table) ([MAME] intv.cpp, [INTV-TECH]);
;;;;   - Optional external EXEC (1000h-1FFFh), GROM (3000h-37FFh), and ECS banked ROMs;
;;;;   - Clean-room HLE stub EXEC at 1000h (reset) and 1004h (VBlank INTRM -> 0100h/0101h ISR).

(in-package :sys.intv)

(defun cart-clear ()
  "clear all cartridge ROM banks and Intellicart segment state"
  (dotimes (i 16) (setf (aref *page-bank* i) 0))
  (dotimes (i 64) (setf (aref *page-has-bank* i) 0))
  (dotimes (i 32)
    (setf (aref *icart-attr* i) 0
          (aref *icart-bank* i) (ash i 3)))
  (dotimes (i 256) (setf (aref *icart-seg-present* i) 0))
  (setq *icart-active* 0 *cart-words* 0 *cart-entry* #x5000)
  nil)

(defun cart-put-word (page bank off word)
  (declare (type u32 page bank off) (type u16 word))
  (setf (aref *page-has-bank* (+ (* page 4) bank)) 1)
  (mem-write 16 (intv-cart-slot-addr page bank off) word :be)
  nil)

(defun cart-parse-entry ()
  "resolve cartridge start address from Intellivision header BIDECLE at 5004h-5005h or fallback 5000h"
  (let* ((lo (logand (intv-cart-read16 #x5004) #xFF))
         (hi (logand (intv-cart-read16 #x5005) #xFF))
         (ent (logior lo (ash hi 8))))
    (declare (type u16 lo hi ent))
    (if (and (>= ent #x5000) (< ent #xFFFF)
             (/= (intv-cart-read16 ent) #xFFFF))
        (setq *cart-entry* ent)
        (setq *cart-entry* #x5000)))
  nil)

(declaim (type (simple-array u8 (7)) *intv-std-segs*))
(defparameter *intv-std-segs*
  (make-array 7 :element-type 'u8 :initial-contents '(5 6 13 15 9 10 11)))

(defun cart-load-int-bin (src len)
  "load raw big-endian .int/.bin image of LEN bytes from staging address SRC"
  (declare (type u32 src len))
  (let ((nwords (ash len -1))
        (widx 0))
    (declare (type u32 nwords widx))
    (when (= nwords 0) (return-from cart-load-int-bin 1))
    ;; Standard Intellivision ROM segments in order:
    ;;   5000h-6FFFh (8 KiW), D000h-DFFFh (4 KiW), F000h-FFFFh (4 KiW), 9000h-BFFFh (12 KiW)
    (dotimes (si 7)
      (let ((page (aref *intv-std-segs* si)))
        (declare (type u8 page))
        (dotimes (off 4096)
          (when (>= widx nwords) (return))
          (let ((w (mem-read 16 (+ src (ash widx 1)) :be)))
            (declare (type u16 w))
            (cart-put-word page 0 off w)
            (setq widx (+ widx 1))))))
    (setq *cart-words* widx)
    (cart-parse-entry)
    0))

(defun cart-load-rom-icart (src len)
  "load Intellicart / Cuttle Cart 3 (.rom) format of LEN bytes from staging address SRC"
  (declare (type u32 src len))
  (when (< len 5) (return-from cart-load-rom-icart 1))
  (let* ((nsegs (mem-read 8 (+ src 1)))
         (nchk  (mem-read 8 (+ src 2)))
         (pos 3)
         (total 0))
    (declare (type u8 nsegs nchk) (type u32 pos total))
    (when (/= (logand (+ nsegs nchk) #xFF) #xFF)
      (return-from cart-load-rom-icart 1))
    ;; Zero Intellicart 64 KiW backing memory before populating segments
    (dotimes (i 65536) (mem-write 16 (+ +icart-mem+ (ash i 1)) #xFFFF :be))
    (setq *icart-active* 1)
    ;; Read each segment: start_hi (1B), end_hi (1B), words ((end-start+1)*256 * 2B), CRC16 (2B)
    (dotimes (s nsegs)
      (when (> (+ pos 2) len) (return))
      (let* ((s-hi (mem-read 8 (+ src pos)))
             (e-hi (mem-read 8 (+ src pos 1)))
             (pages (if (>= e-hi s-hi) (+ (- e-hi s-hi) 1) 0))
             (words (ash pages 8)))
        (declare (type u8 s-hi e-hi) (type u32 pages words))
        (setq pos (+ pos 2))
        (when (> (+ pos (ash words 1)) len) (return))
        (dotimes (p pages)
          (setf (aref *icart-seg-present* (logand (+ s-hi p) #xFF)) 1))
        (let ((base-word (ash (the u32 s-hi) 8)))
          (declare (type u32 base-word))
          (dotimes (i words)
            (let ((w (mem-read 16 (+ src pos) :be))
                  (wa (logand (+ base-word i) #xFFFF)))
              (declare (type u16 w) (type u32 wa))
              (mem-write 16 (+ +icart-mem+ (ash wa 1)) w :be)
              (setq pos (+ pos 2) total (+ total 1)))))
        ;; Skip per-segment 16-bit CRC
        (when (<= (+ pos 2) len) (setq pos (+ pos 2)))))
    ;; Parse 16-byte attribute table (32 nibbles for 2 KiW blocks: R=1, W=2, N=4, B=8)
    (when (<= (+ pos 16) len)
      (dotimes (b 16)
        (let ((byte (mem-read 8 (+ src pos b))))
          (declare (type u8 byte))
          (setf (aref *icart-attr* (* b 2)) (logand byte #x0F)
                (aref *icart-attr* (+ (* b 2) 1)) (logand (ash byte -4) #x0F))))
      (setq pos (+ pos 16)))
    ;; Default READ permission for all loaded segments if attribute table was omitted or zeroed
    (dotimes (seg 256)
      (when (/= (aref *icart-seg-present* seg) 0)
        (let ((blk (ash seg -3)))
          (declare (type u8 blk))
          (when (= (aref *icart-attr* blk) 0)
            (setf (aref *icart-attr* blk) 1)))))
    (setq *cart-words* total)
    (cart-parse-entry)
    0))

(defun cart-load-bytes (src len)
  "auto-detect and load .rom (Intellicart/CC3) or .int/.bin cartridge image from SRC"
  (declare (type u32 src len))
  (when (or (= len 0) (> len #x80000))
    (return-from cart-load-bytes 1))
  (cart-clear)
  (let ((b0 (mem-read 8 src))
        (b1 (if (>= len 2) (mem-read 8 (+ src 1)) 0))
        (b2 (if (>= len 3) (mem-read 8 (+ src 2)) 0)))
    (declare (type u8 b0 b1 b2))
    (if (and (>= len 5)
             (or (= b0 #xA8) (= b0 #x41) (= b0 #x61))
             (= (logand (+ b1 b2) #xFF) #xFF))
        (cart-load-rom-icart src len)
        (cart-load-int-bin src len))))

(defun cart-load (arg)
  "load Intellivision cartridge ROM (.int, .bin, .rom) from command-line argument ARG -> 0 or error"
  (declare (type u32 arg))
  (let ((tmp (stage-alloc #x80000)))
    (declare (type u32 tmp))
    (when (= tmp 0) (return-from cart-load 1))
    (arg-file-load (size arg tmp 2 #x80000) "run" "Intellivision cartridge ROM"
      (cart-load-bytes tmp size))))

(defun exec-load (arg)
  "load optional 8 KiB (4 KiW) Intellivision EXEC ROM (1000h-1FFFh) -> 0 or error"
  (declare (type u32 arg))
  (let ((tmp (stage-alloc #x2000)))
    (declare (type u32 tmp))
    (when (= tmp 0) (return-from exec-load 1))
    (arg-file-load (size arg tmp #x2000 #x2000) "run" "Intellivision EXEC ROM"
      (dotimes (i 4096)
        (setf (aref *exec-rom* i) (logand (mem-read 16 (+ tmp (ash i 1)) :be) #x3FF)))
      (setq *exec-loaded* 1)
      0)))

(defun grom-load (arg)
  "load optional 2 KiB Intellivision GROM (3000h-37FFh) -> 0 or error"
  (declare (type u32 arg))
  (let ((tmp (stage-alloc #x800)))
    (declare (type u32 tmp))
    (when (= tmp 0) (return-from grom-load 1))
    (arg-file-load (size arg tmp #x800 #x800) "run" "Intellivision GROM"
      (dotimes (i 2048)
        (setf (aref *grom* i) (mem-read 8 (+ tmp i))))
      (setq *grom-loaded* 1)
      0)))

(defun ecs-rom-load (arg)
  "load optional 24 KiB (12 KiW) ECS ROM into banked pages 2000h(bank 1), 7000h(bank 0), E000h(bank 1)"
  (declare (type u32 arg))
  (let ((tmp (stage-alloc #x6000)))
    (declare (type u32 tmp))
    (when (= tmp 0) (return-from ecs-rom-load 1))
    (arg-file-load (size arg tmp #x6000 #x6000) "run" "Intellivision ECS ROM"
      (dotimes (off 4096)
        (cart-put-word 2  1 off (mem-read 16 (+ tmp (ash off 1)) :be))
        (cart-put-word 7  0 off (mem-read 16 (+ tmp #x2000 (ash off 1)) :be))
        (cart-put-word 14 1 off (mem-read 16 (+ tmp #x4000 (ash off 1)) :be)))
      (setq *ecs-loaded* 1)
      0)))

;;; ---- Clean-Room HLE Stub EXEC (1000h Reset + 1004h VBlank INTRM Dispatcher) --------------

(defmacro defcp1610-table (name origin &rest forms)
  "assemble CP1610 FORMS at ORIGIN into a top-level typed u16 array global NAME"
  (let ((words (cp1610-assemble forms origin)))
    `(progn
       (declaim (type (simple-array u16 (,(length words))) ,name))
       (defparameter ,name
         (make-array ,(length words) :element-type 'u16 :initial-contents ',words)))))

;; 1000h: J 1010h (jump over 1004h interrupt vector)
(defcp1610-table *stub-boot-code* #x1000
  (:j #x1010))

;; 1004h: J 1020h (VBlank ISR trampoline)
(defcp1610-table *stub-isr-vec* #x1004
  (:j #x1020))

;; 1010h: DIS; MVII #02F0h, R6; CLRR R0; MVO R0, 0020h (enable STIC); EIS; J *cart-entry* (10 words)
(defcp1610-table *stub-init-code* #x1010
  (:dis)
  (:mvii #x02F0 6)
  (:clrr 0)
  (:mvo 0 #x0020)
  (:eis)
  (:j #x5000))

;; 1020h: VBlank ISR: save R0..R5, write STIC 0020h handshake, dispatch 0100h/0101h ISR vector if non-zero,
;;        restore R5..R0, EIS, PULR R7
(defcp1610-table *stub-isr-code* #x1020
  (:pshr 0) (:pshr 1) (:pshr 2)
  (:pshr 3) (:pshr 4) (:pshr 5)
  (:mvo 0 #x0020)
  (:mvii #x0100 4)
  (:sdbd)
  (:mvi@ 4 0)
  (:cmpi 0 0)
  (:beq isr-done)
  (:mvii isr-done 5)
  (:jr 0)
  (:label isr-done)
  (:pulr 5) (:pulr 4) (:pulr 3)
  (:pulr 2) (:pulr 1) (:pulr 0)
  (:eis)
  (:pulr 7))

(defun intv-install-stub-exec ()
  "install minimal CP1610 stub EXEC at 1000h (reset -> cart entry) and 1004h (VBlank ISR -> 0100h/0101h)"
  (dotimes (i 4096) (setf (aref *exec-rom* i) #x000)) ; HLT fill
  (dotimes (i (length *stub-boot-code*))
    (setf (aref *exec-rom* (+ #x000 i)) (aref *stub-boot-code* i)))
  (dotimes (i (length *stub-isr-vec*))
    (setf (aref *exec-rom* (+ #x004 i)) (aref *stub-isr-vec* i)))
  (dotimes (i (length *stub-init-code*))
    (setf (aref *exec-rom* (+ #x010 i)) (aref *stub-init-code* i)))
  ;; Patch J target at 1017h..1019h to *cart-entry*
  (setf (aref *exec-rom* #x017) #x004
        (aref *exec-rom* #x018) (logior #x300 (logand (ash *cart-entry* -8) #xFC))
        (aref *exec-rom* #x019) (logand *cart-entry* #x3FF))
  (dotimes (i (length *stub-isr-code*))
    (setf (aref *exec-rom* (+ #x020 i)) (aref *stub-isr-code* i)))
  nil)
