;;;; boot.lisp - what the LoongArch virt board starts from: the flashes, a kernel, its command line and initial RAM disk.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As [QEMU]'s hw/loongarch/boot.c. With firmware in flash 0 a kernel goes to fw_cfg, for the firmware to load. Without,
;;;; the board loads it (an ELF64, or Linux's PE image by its header, also in an EFI zboot image) and puts in the first MiB:
;;;;
;;;;   0          the command line
;;;;   10000h     an EFI system table, whose configuration tables are at 20000h: the initial RAM disk's, the
;;;;              devicetree's
;;;;   100000h    the devicetree
;;;;
;;;; and in flash 0 a few instructions that load a0 = 1, a1 = the command line, a2 = the system table and go to the
;;;; kernel's entry. QEMU also gives a boot memory map; its table there says that it holds 0 bytes, so it is left out.
;;;; The files stay in the staging area, and each reset puts them in RAM again (QEMU's ROM blobs).

(in-package :sys.virt.loong)

(defconstant +em-loongarch+ 258)
(defconstant +systab+ #x10000)
(defconstant +tables+ #x20000)
(defconstant +fdt-at+ #x100000)
(defconstant +cmdline-max+ 512)
(defconstant +phys-mask+ #x0000FFFFFFFFFFFF)     ; cpu_loongarch_virt_to_phys: the windows' 16 bits off
(defconstant +linux-pe-magic+ #x818223CD)
(defconstant +file-max+ #x10000000)

(declaim (type u32 *kernel* *kernel-size* *initrd* *initrd-size* *append* *append-len* *items* *items-top* *file-ea*
               *file-size*)
         (type u64 *entry* *kernel-high* *kernel-bytes* *initrd-at*)
         (type u8 *firmware* *fdt-ready*))
(defparameter *kernel* 0)                ; the kernel's file, staged, and its size
(defparameter *kernel-size* 0)
(defparameter *initrd* 0)
(defparameter *initrd-size* 0)
(defparameter *append* 0)                ; the command line, a NUL after it
(defparameter *append-len* 0)
(defparameter *items* 0)                 ; fw_cfg's small items
(defparameter *items-top* 0)
(defparameter *file-ea* 0)               ; the file that LOAD-FILE read
(defparameter *file-size* 0)
(defparameter *entry* 0)                 ; the kernel's, physical
(defparameter *kernel-high* 0)           ; the first address after it
(defparameter *kernel-bytes* 0)          ; its segments' bytes
(defparameter *initrd-at* 0)
(defparameter *firmware* 0)              ; 1: flash 0 is a file's
(defparameter *fdt-ready* 0)

;;; ---- files ---------------------------------------------------------------------------------------

(defun load-file (path len room at)
  "the file named by the LEN bytes at PATH, ROOM bytes at most, to AT (0: to the staging area) -> FMT-OK, *FILE-EA*,
   *FILE-SIZE*, or FMT-E-IO (said)"
  (declare (type u32 path len room at))
  (let ((h (host-file-open path len)) (r fmt-e-io))
    (declare (type s32 h r))
    (when (>= h 0)
      (let ((size (host-file-size h)))
        (declare (type s64 size))
        (when (and (> size 0) (<= size room))
          (setq *file-size* (wrap 32 size)
                *file-ea* (if (= at 0) (stage-alloc *file-size*) at))
          (when (and (/= *file-ea* 0) (= (host-file-read h 0 *file-ea* *file-size*) size)) (setq r fmt-ok))))
      (host-file-close h))
    (when (/= r fmt-ok)
      (say 0 "virt-loong: a file cannot be read, is empty or is larger than " (udec (ash room -20)) " MiB"))
    r))

(defun la-virt-load-kernel (path len)
  (declare (type u32 path len))
  (let ((r (load-file path len +file-max+ 0)))
    (declare (type s32 r))
    (when (= r fmt-ok) (setq *kernel* *file-ea* *kernel-size* *file-size* r (unpack-zboot)))
    r))

(defun la-virt-load-initrd (path len)
  (declare (type u32 path len))
  (let ((r (load-file path len +file-max+ 0)))
    (declare (type s32 r))
    (when (= r fmt-ok) (setq *initrd* *file-ea* *initrd-size* *file-size*))
    r))

(defun la-virt-load-input (path len)
  "what the console receives"
  (declare (type u32 path len))
  (let ((r (load-file path len +file-max+ 0)))
    (declare (type s32 r))
    (when (= r fmt-ok) (setq *input-ea* *file-ea* *input-size* *file-size*))
    r))

(defun la-virt-load-flash (n path len)
  "flash N (0 or 1) from its first byte: the rest stays zero"
  (declare (type u32 n path len))
  (let ((r (load-file path len (wrap 32 (at :flash-size)) (wrap 32 (if (= n 0) (at :flash0) (at :flash1))))))
    (declare (type s32 r))
    (when (and (= r fmt-ok) (= n 0)) (setq *firmware* 1))
    r))

(defun la-virt-set-append (ea len)
  "the kernel's command line: the LEN bytes at EA, a NUL after them"
  (declare (type u32 ea len))
  (setq *append* ea *append-len* (min len (- +cmdline-max+ 1)))
  (mem-write 8 (+ ea *append-len*) 0)
  nil)

(defun la-virt-attach-disk (path len)
  (declare (type u32 path len))
  (cond ((= (blk-open *blk0* path len 512) 1) (setq *disk-present* 1) fmt-ok)
        (t fmt-e-io)))

;;; ---- a kernel in RAM -----------------------------------------------------------------------------

(defun le16-at (ea) (declare (type u32 ea)) (mem-read 16 ea :le))
(defun le32-at (ea) (declare (type u32 ea)) (mem-read 32 ea :le))
(defun le64-at (ea) (declare (type u32 ea)) (mem-read 64 ea :le))
(defun put32 (ea v) (declare (type u32 ea v)) (mem-write 32 ea v :le) nil)
(defun put64 (ea v) (declare (type u32 ea) (type u64 v)) (mem-write 64 ea v :le) nil)

(defun kernel-refused ()
  (say 0 "virt-loong: the kernel is no LoongArch ELF64 or Linux PE image, or RAM has no room for it")
  fmt-e-format)

(defun place-elf ()
  "each loadable segment at its physical address"
  (let* ((k *kernel*) (size *kernel-size*) (ph (le64-at (+ k 32))) (step (le16-at (+ k 54))) (count (le16-at (+ k 56))))
    (declare (type u32 k size step count) (type u64 ph))
    (when (or (< step 56) (> ph size) (> (* step count) (- size ph))) (return-from place-elf (kernel-refused)))
    (setq *entry* (logand (le64-at (+ k 24)) +phys-mask+) *kernel-high* 0 *kernel-bytes* 0)
    (dotimes (i count)
      (let ((p (wrap 32 (+ k ph (* i step)))))
        (declare (type u32 p))
        (when (= (le32-at p) 1)
          (let ((off (le64-at (+ p 8))) (pa (logand (le64-at (+ p 24)) +phys-mask+)) (file (le64-at (+ p 32)))
                (mem (le64-at (+ p 40))))
            (declare (type u64 off pa file mem))
            (when (> mem 0)
              (when (or (> file mem) (> off size) (> file (- size off)) (not (ram-p pa mem)))
                (return-from place-elf (kernel-refused)))
              (guest-move (wrap 32 pa) (wrap 32 (+ k off)) (wrap 32 file))
              (guest-zero (wrap 32 (+ pa file)) (wrap 32 (- mem file)))
              (setq *kernel-high* (max *kernel-high* (+ pa mem)) *kernel-bytes* (+ *kernel-bytes* mem)))))))
    fmt-ok))

(defun place-linux ()
  "Linux's image ([QEMU] struct loongarch_linux_hdr): the entry at 8, the load address at 24, both perhaps virtual"
  (let* ((k *kernel*) (size *kernel-size*) (low (logand (le64-at (+ k 24)) +phys-mask+)))
    (declare (type u32 k size) (type u64 low))
    (when (not (ram-p low size)) (return-from place-linux (kernel-refused)))
    (guest-move (wrap 32 low) k size)
    (setq *entry* (logand (le64-at (+ k 8)) +phys-mask+) *kernel-high* (+ low size) *kernel-bytes* size)
    fmt-ok))

;; [QEMU] hw/core/loader.c, struct linux_efi_zboot_header: "MZ", "zimg" at 4, the payload's offset at 8 and size at 12,
;; the name of its compression at 24. The payload is a gzip member (RFC 1952: 10 bytes and no optional field, as the kernel's
;; build writes it; the CRC-32 and the size are its last 8 bytes)
(defconstant +zimg+ #x676D697A)
(defun unpack-zboot ()
  "a compressed EFI image of Linux becomes the image in it, in the staging area; another kernel stays as it is"
  (let ((k *kernel*) (size *kernel-size*))
    (declare (type u32 k size))
    (when (or (< size 64) (/= (le16-at k) #x5A4D) (/= (le32-at (+ k 4)) +zimg+)) (return-from unpack-zboot fmt-ok))
    (let ((off (le32-at (+ k 8))) (n (le32-at (+ k 12))))
      (declare (type u32 off n))
      (when (or (> off size) (> n (- size off)) (< n 18)
                (/= (le32-at (+ k 24)) #x70697A67)                                ; "gzip"
                (/= (logand (le32-at (+ k off)) #xFFFFFFFF) #x00088B1F))
        (say 0 "virt-loong: the kernel is an EFI zboot image that is damaged or not compressed with gzip")
        (return-from unpack-zboot fmt-e-format))
      (let* ((usize (le32-at (+ k off n -4))) (out (if (or (= usize 0) (> usize +file-max+)) 0 (stage-alloc usize)))
             (got (if (= out 0) -1 (inflate (+ k off 10) (- n 18) out usize))))
        (declare (type u32 usize out) (type (signed-byte 64) got))
        (when (or (/= got usize) (/= (crc32 out usize) (le32-at (+ k off n -8))))
          (say 0 "virt-loong: the kernel's EFI zboot image does not unpack")
          (return-from unpack-zboot fmt-e-format))
        (setq *kernel* out *kernel-size* usize)
        fmt-ok))))

(defun place-kernel ()
  (let ((k *kernel*))
    (declare (type u32 k))
    (cond ((< *kernel-size* 64) (kernel-refused))
          ((and (= (le32-at k) #x464C457F) (= (mem-read 8 (+ k 4)) 2) (= (mem-read 8 (+ k 5)) 1)
                (= (le16-at (+ k 18)) +em-loongarch+))
           (place-elf))
          ((and (= (le16-at k) #x5A4D) (= (le32-at (+ k 56)) +linux-pe-magic+)) (place-linux))
          (t (kernel-refused)))))

(defun place-initrd ()
  "after the kernel and the room that it may unpack into, else at the start of the high RAM"
  (when (= *initrd-size* 0) (return-from place-initrd fmt-ok))
  (let ((at (logand (+ *kernel-high* (* 4 *kernel-bytes*) #xFFFF) #xFFFFFFFFFFFF0000)))
    (declare (type u64 at))
    (when (> (+ at *initrd-size*) (low-size)) (setq at (at :high-base)))
    (when (not (ram-p at *initrd-size*))
      (say 0 "virt-loong: RAM has no room for the initial RAM disk")
      (return-from place-initrd fmt-e-format))
    (setq *initrd-at* at)
    (guest-move (wrap 32 at) *initrd* *initrd-size*)
    fmt-ok))

;;; ---- what the kernel is given --------------------------------------------------------------------

(defmacro put-guid (ea a b c &rest bytes)
  "an EFI GUID as its fields are written"
  `(progn (put32 ,ea ,a) (put32 (+ ,ea 4) ,(logior b (ash c 16)))
          ,@(loop for x in bytes for i from 8 collect `(mem-write 8 (+ ,ea ,i) ,x))
          nil))

(defun place-info ()
  "the first MiB"
  (guest-zero 0 +fdt-at+)
  (guest-move 0 *append* *append-len*)
  ;; the EFI system table (UEFI 2.10, 4.3); revision and CRC as QEMU leaves them
  (put64 +systab+ #x5453595320494249)
  (put32 (+ +systab+ 8) 120)
  (put32 (+ +systab+ 32) #x10000)
  (put64 (+ +systab+ 104) 2)
  (put64 (+ +systab+ 112) +tables+)
  (put-guid +tables+ #x5568E427 #x68FC #x4F3D #xAC #x74 #xCA #x55 #x52 #x31 #xCC #x68)
  (put64 (+ +tables+ 16) (+ +tables+ #x100))
  (put64 (+ +tables+ #x100) *initrd-at*)
  (put64 (+ +tables+ #x108) *initrd-size*)
  (put-guid (+ +tables+ 24) #xB1B621D5 #xF19C #x41A5 #x83 #x0B #xD9 #x15 #x2C #x69 #xAA #xE0)
  (put64 (+ +tables+ 40) +fdt-at+)
  nil)

(defun place-tree ()
  "the devicetree, which firmware finds there too -> FMT-OK, or an error; only a kernel placed here has its RAM disk"
  (when (= *fdt-ready* 0) (setq *fdt-ready* 1) (fdt-init #x10000 #x10000))
  (let ((n (tree-blob *append* *append-len* *initrd-at* (if (= *firmware* 1) 0 *initrd-size*))))
    (declare (type u32 n))
    (if (or (= n 0) (not (ram-p +fdt-at+ n)))
        fmt-e-format
        (progn (guest-move +fdt-at+ *fdt-out* n) fmt-ok))))

(defmacro put-words (ea &rest words)
  `(progn ,@(loop for w in words for i from 0 collect `(put32 (+ ,ea ,(* 4 i)) ,w)) nil))

(defun place-start ()
  "the instructions in flash 0: EENTRY = 0, CRMD.IE = 0, a0-a2 and the entry from the 4 doublewords at +40"
  (let ((ea (wrap 32 (at :flash0))))
    (declare (type u32 ea))
    (put-words ea
      #x0400302C                         ; csrwr   $t0, 0xc
      #x0380100C                         ; ori     $t0, $zero, 4
      #x04000180                         ; csrxchg $zero, $t0, 0
      #x1800000D                         ; pcaddi  $t1, 0
      #x28C071A4                         ; ld.d    $a0, $t1, 28
      #x28C091A5                         ; ld.d    $a1, $t1, 36
      #x28C0B1A6                         ; ld.d    $a2, $t1, 44
      #x28C0D1AC                         ; ld.d    $t0, $t1, 52
      #x00150181                         ; move    $ra, $t0
      #x4C000020)                        ; jirl    $zero, $ra, 0
    (put64 (+ ea 40) 1)
    (put64 (+ ea 48) 0)
    (put64 (+ ea 56) +systab+)
    (put64 (+ ea 64) *entry*))
  nil)

;;; ---- fw_cfg --------------------------------------------------------------------------------------

(defun item-room (n)
  "N bytes of the items' page, 8-byte aligned"
  (declare (type u32 n))
  (prog1 *items-top* (setq *items-top* (logand (+ *items-top* n 7) #xFFFFFFF8))))

(defun item (key bytes v)
  "item KEY: V in BYTES bytes (2, 4 or 8), little-endian"
  (declare (type u32 key bytes) (type u64 v))
  (let ((ea (item-room bytes)))
    (declare (type u32 ea))
    (put64 ea v)
    (fwcfg-add *fwcfg* key ea bytes))
  nil)

(defun place-items ()
  "[QEMU] virt_fw_cfg_init, fw_cfg_add_kernel_info, and the file etc/memmap: { address, length, type 1, 0 } a region"
  (when (= *items* 0) (setq *items* (stage-alloc 4096)))
  (setq *items-top* *items*)
  (fwcfg-clear *fwcfg*)
  (fwcfg-set-memory *fwcfg* 0 (if (> (high-size) 0) (+ (at :high-base) (high-size)) (low-size)))
  (item 0 4 #x554D4551)                  ; "QEMU"
  (item 1 4 3)                           ; the interface's version, and DMA
  (item 3 8 *ram-size*)
  (item 5 2 1)
  (item #xF 2 1)
  (let ((map (item-room 48)) (name (item-room 16)))
    (declare (type u32 map name))
    (put64 map 0) (put64 (+ map 8) (low-size)) (put64 (+ map 16) 1)
    (put64 (+ map 24) (at :high-base)) (put64 (+ map 32) (high-size)) (put64 (+ map 40) 1)
    ;; "etc/memmap"
    (put64 name #x6D6D656D2F637465) (put64 (+ name 8) #x7061)
    (fwcfg-add-file *fwcfg* name map (if (> (high-size) 0) 48 24)))
  (when (and (= *firmware* 1) (> *kernel-size* 0))
    (item #x08 4 *kernel-size*)
    (fwcfg-add *fwcfg* #x11 *kernel* *kernel-size*)
    (when (> *initrd-size* 0)
      (item #x0B 4 *initrd-size*)
      (fwcfg-add *fwcfg* #x12 *initrd* *initrd-size*))
    (when (> *append-len* 0)
      (item #x14 4 (+ *append-len* 1))
      (fwcfg-add *fwcfg* #x15 *append* (+ *append-len* 1))))
  nil)

(defun boot-images ()
  "what a reset finds in RAM, in the flashes and in fw_cfg -> FMT-OK, or an error (said)"
  (pflash-attach *flash0* (wrap 32 (at :flash0)) (wrap 32 (at :flash-size)) 0)
  (pflash-attach *flash1* (wrap 32 (at :flash1)) (wrap 32 (at :flash-size)) 0)
  (place-items)
  (when (= *firmware* 1) (return-from boot-images (place-tree)))
  (when (= *kernel-size* 0)
    (say 0 "virt-loong: no kernel and no firmware: name an IMAGE or --bios")
    (return-from boot-images fmt-e-format))
  (let ((r (place-kernel)))
    (declare (type s32 r))
    (when (= r fmt-ok) (setq r (place-initrd)))
    (when (= r fmt-ok) (place-info) (setq r (place-tree)))
    (when (= r fmt-ok) (place-start))
    r))
