;;;; prg.lisp - Atari ST GEMDOS .PRG/.TOS executable loader (with relocation) and optional TOS ROM loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GEMDOS executable header (28 bytes, big-endian):
;;;;   +00  u16  magic ($601A)
;;;;   +02  u32  tsize (TEXT segment length)
;;;;   +06  u32  dsize (DATA segment length)
;;;;   +10  u32  bsize (BSS segment length)
;;;;   +14  u32  ssize (symbol table length)
;;;;   +18  u32  reserved
;;;;   +22  u32  prgflags
;;;;   +26  u16  absflag (0 = relocation table follows TEXT+DATA+SYM)
;;;;
;;;; A 256-byte GEMDOS basepage is populated at +PRG-LOAD-BASE+ ($010000) and
;;;; TEXT+DATA is loaded immediately after at $010100. When a non-GEMDOS flat
;;;; binary is given, it is loaded raw at $010000.

(in-package :sys.st)

(defun st-buf-be16 (buf off)
  (declare (type u32 buf off))
  (logior (ash (mem-read 8 (+ buf off)) 8)
          (mem-read 8 (+ buf off 1))))

(defun st-buf-be32 (buf off)
  (declare (type u32 buf off))
  (logior (ash (st-buf-be16 buf off) 16)
          (st-buf-be16 buf (+ off 2))))

(defun st-ram-write32 (addr v)
  (declare (type u32 addr v))
  (when (< (+ addr 3) *ram-size*)
    (code-range-check addr 4)
    (mem-write 8 (+ +ram+ addr)     (logand (ash v -24) #xFF))
    (mem-write 8 (+ +ram+ addr 1)   (logand (ash v -16) #xFF))
    (mem-write 8 (+ +ram+ addr 2)   (logand (ash v -8)  #xFF))
    (mem-write 8 (+ +ram+ addr 3)   (logand v           #xFF)))
  nil)

(defun st-ram-read32 (addr)
  (declare (type u32 addr))
  (if (< (+ addr 3) *ram-size*)
      (logior (ash (mem-read 8 (+ +ram+ addr))   24)
              (ash (mem-read 8 (+ +ram+ addr 1)) 16)
              (ash (mem-read 8 (+ +ram+ addr 2)) 8)
              (mem-read 8 (+ +ram+ addr 3)))
      0))

(defun prg-apply-reloc (buf size reloc-off text-base img-len)
  "apply GEMDOS relocation table starting at RELOC-OFF inside BUF"
  (declare (type u32 buf size reloc-off text-base img-len))
  (when (<= (+ reloc-off 4) size)
    (let ((first (st-buf-be32 buf reloc-off)))
      (declare (type u32 first))
      (when (/= first 0)
        (let ((off first) (pos (+ reloc-off 4)))
          (declare (type u32 off pos))
          (when (<= (+ off 4) img-len)
            (let ((addr (+ text-base off)))
              (declare (type u32 addr))
              (st-ram-write32 addr (wrap 32 (+ (st-ram-read32 addr) text-base)))))
          (loop while (< pos size) do
            (let ((b (mem-read 8 (+ buf pos))))
              (declare (type u8 b))
              (setq pos (+ pos 1))
              (cond
                ((= b 0) (return))
                ((= b 1) (setq off (+ off 254)))
                (t
                 (setq off (+ off b))
                 (when (<= (+ off 4) img-len)
                   (let ((addr (+ text-base off)))
                     (declare (type u32 addr))
                     (st-ram-write32 addr (wrap 32 (+ (st-ram-read32 addr) text-base)))))))))))))
  nil)

(defun prg-load-bytes (buf size)
  "load a GEMDOS .PRG/.TOS (or raw 68000 binary) staged at BUF (SIZE bytes) -> 0 or fmt-e-format"
  (declare (type u32 buf size))
  (cond
    ((< size 2)
     (say 0 "st: image is smaller than 2 bytes")
     fmt-e-format)
    ;; GEMDOS executable ($601A)
    ((and (>= size 28) (= (st-buf-be16 buf 0) #x601A))
     (let* ((tsize (st-buf-be32 buf 2))
            (dsize (st-buf-be32 buf 6))
            (bsize (st-buf-be32 buf 10))
            (ssize (st-buf-be32 buf 14))
            (absflag (st-buf-be16 buf 26))
            (img-len (+ tsize dsize))
            (bp +prg-load-base+)
            (text-base (+ bp #x100))
            (data-base (+ text-base tsize))
            (bss-base (+ data-base dsize))
            (end-addr (+ bss-base bsize)))
       (declare (type u32 tsize dsize bsize ssize img-len bp text-base data-base bss-base end-addr)
                (type u16 absflag))
       (cond
         ((> (+ 28 img-len) size)
          (say 0 "st: GEMDOS PRG truncated (need " (udec (+ 28 img-len)) " bytes, have " (udec size) ")")
          fmt-e-format)
         ((> end-addr *ram-size*)
          (say 0 "st: GEMDOS PRG exceeds ST RAM (" (hex end-addr 6) " > " (hex *ram-size* 6) ")")
          fmt-e-format)
         (t
          ;; Populate 256-byte GEMDOS basepage
          (dotimes (i #x100) (mem-write 8 (+ +ram+ bp i) 0))
          (st-ram-write32 (+ bp #x00) bp)               ; p_lowtpa
          (st-ram-write32 (+ bp #x04) (- *ram-size* #x8000)) ; p_hitpa
          (st-ram-write32 (+ bp #x08) text-base)        ; p_tbase
          (st-ram-write32 (+ bp #x0C) tsize)            ; p_tlen
          (st-ram-write32 (+ bp #x10) data-base)        ; p_dbase
          (st-ram-write32 (+ bp #x14) dsize)            ; p_dlen
          (st-ram-write32 (+ bp #x18) bss-base)         ; p_bbase
          (st-ram-write32 (+ bp #x1C) bsize)            ; p_blen
          ;; Copy TEXT + DATA
          (dotimes (i img-len)
            (mem-write 8 (+ +ram+ text-base i) (mem-read 8 (+ buf 28 i))))
          ;; Zero BSS
          (dotimes (i bsize)
            (mem-write 8 (+ +ram+ bss-base i) 0))
          ;; Apply relocation fixups if absflag == 0
          (when (= absflag 0)
            (let ((reloc-off (+ 28 img-len ssize)))
              (declare (type u32 reloc-off))
              (when (< reloc-off size)
                (prg-apply-reloc buf size reloc-off text-base img-len))))
          (setq *prg-basepage* bp
                *prg-entry* text-base)
          (say 1 "st: GEMDOS PRG loaded at $" (hex text-base 6) " (text " (udec tsize)
               ", data " (udec dsize) ", bss " (udec bsize) ")")
          0))))
    ;; Raw flat binary fallback loaded at +prg-load-base+
    (t
     (if (> (+ +prg-load-base+ size) *ram-size*)
         (progn
           (say 0 "st: raw binary (" (udec size) " bytes) exceeds ST RAM")
           fmt-e-format)
         (progn
           (dotimes (i size)
             (mem-write 8 (+ +ram+ +prg-load-base+ i) (mem-read 8 (+ buf i))))
           (setq *prg-basepage* +prg-load-base+
                 *prg-entry* +prg-load-base+)
           (say 1 "st: raw binary loaded at $" (hex +prg-load-base+ 6) " (" (udec size) " bytes)")
           0)))))

(defun prg-load (path-arg)
  "load a .prg/.tos (or raw binary) file named by CLI arg PATH-ARG -> 0 or error"
  (declare (type u32 path-arg))
  (let ((buf 0))
    (declare (type u32 buf))
    (arg-file-load (size path-arg (setq buf (stage-alloc size)) 2 +ram-max+) "st" "the program image"
      (prg-load-bytes buf size))))

(defun tos-load-bytes (buf size)
  "load a TOS ROM image staged at BUF (192 KiB -> $FC0000, 256 KiB -> $E00000) -> 0 or fmt-e-format"
  (declare (type u32 buf size))
  (if (or (< size #x10000) (> size +rom-max+))
      (progn
        (say 0 "st: TOS ROM size (" (udec size) " bytes) out of supported range (64..256 KiB)")
        fmt-e-format)
      (progn
        (dotimes (i size)
          (mem-write 8 (+ +rom+ i) (mem-read 8 (+ buf i))))
        (setq *rom-size* size
              *rom-base* (if (> size #x30000) #x00E00000 #x00FC0000))
        (say 1 "st: TOS ROM loaded (" (udec size) " bytes) at $" (hex *rom-base* 6))
        0)))

(defun tos-load (path-arg)
  "load an optional TOS ROM file named by CLI arg PATH-ARG -> 0 or error"
  (declare (type u32 path-arg))
  (let ((buf 0))
    (declare (type u32 buf))
    (arg-file-load (size path-arg (setq buf (stage-alloc size)) #x10000 +rom-max+) "st" "the TOS ROM"
      (tos-load-bytes buf size))))
