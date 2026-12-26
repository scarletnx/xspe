;;;; board.lisp - Qualcomm Snapdragon SM8975 board state, RAM backing, image loader, and IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.qcom)

(defconstant +stop-none+  0)
(defconstant +stop-exit+  1)
(defconstant +stop-fault+ 2)

(defconstant +ram-backing+ #x80000000)       ; base offset of guest DDR in 39-bit wmem
(defconstant +ram-max+     #x40000000)       ; 1 GiB max DDR backing window
(defconstant +elf-magic+   #x464C457F)       ; "\x7FELF"
(defconstant +arm64-magic+ #x644D5241)       ; "ARM\x64" Linux ARM64 Image magic at +0x38
(defconstant +em-aarch64+  183)

;; Standard ARMv8/v9 Generic Timer PPIs (matching src/isa/arm/a64/el.lisp A64-TIMER-LINES)
(defconstant +ppi-cntps+ 29)
(defconstant +ppi-cntp+  30)
(defconstant +ppi-cntv+  27)
(defconstant +ppi-cnthp+ 26)

(declaim (type a64 *cpu*)
         (type qcom-soc *soc*)
         (type u64 *ram-size* *insns* *cycles* *slices* *entry* *dtb-addr*)
         (type u32 *exit-status*)
         (type u8 *stop* *start-el* *image-linux*))

(defvar *cpu* (make-a64))
(defvar *soc* (make-qcom-soc))
(defparameter *ram-size* #x10000000)         ; 256 MiB default
(defparameter *insns* 0)
(defparameter *cycles* 0)
(defparameter *slices* 0)
(defparameter *entry* #x80080000)
(defparameter *dtb-addr* #x88000000)
(defparameter *exit-status* 0)
(defparameter *stop* +stop-none+)
(defparameter *start-el* 3)
(defparameter *image-linux* 0)

;;; ---- DDR Backing Helpers ---------------------------------------------------------------------

(defun qcom-ram-p (pa size)
  (declare (type u64 pa) (type u32 size))
  (let ((base (qcom-ram-base)))
    (declare (type u64 base))
    (and (>= pa base) (<= (+ (- pa base) size) *ram-size*))))

(defun qcom-ram-wmem (pa)
  (declare (type u64 pa))
  (+ +ram-backing+ (- pa (qcom-ram-base))))

(defun qcom-ram-rd (pa size)
  (declare (type u64 pa) (type u32 size))
  (let ((wa (qcom-ram-wmem pa)))
    (declare (type u64 wa))
    (case size
      (1 (wmem-read 8 wa))
      (2 (wmem-read 16 wa))
      (4 (wmem-read 32 wa))
      (t (wmem-read 64 wa)))))

(defun qcom-ram-wr (pa size val)
  (declare (type u64 pa val) (type u32 size))
  (let ((wa (qcom-ram-wmem pa)))
    (declare (type u64 wa))
    (case size
      (1 (wmem-write 8 wa (logand val #xFF)))
      (2 (wmem-write 16 wa (logand val #xFFFF)))
      (4 (wmem-write 32 wa (logand val #xFFFFFFFF)))
      (t (wmem-write 64 wa val))))
  nil)

(defun qcom-copy-ram (pa src len)
  (declare (type u64 pa) (type u32 src len))
  (dotimes (i len)
    (let ((dst (+ pa i)))
      (declare (type u64 dst))
      (when (qcom-ram-p dst 1)
        (qcom-ram-wr dst 1 (mem-read 8 (+ src i))))))
  nil)

(defun qcom-zero-ram (pa len)
  (declare (type u64 pa) (type u32 len))
  (dotimes (i len)
    (let ((dst (+ pa i)))
      (declare (type u64 dst))
      (when (qcom-ram-p dst 1)
        (qcom-ram-wr dst 1 0))))
  nil)

(defun qcom-peek32 (address)
  (declare (type u32 address))
  (let ((pa (+ (qcom-ram-base) address)))
    (declare (type u64 pa))
    (if (qcom-ram-p pa 4) (wrap 32 (qcom-ram-rd pa 4)) 0)))

(defun qcom-pc ()
  (a64-pc *cpu*))

;;; ---- Console Drain & IRQ Synchronisation -----------------------------------------------------

(defun qcom-drain-uart ()
  (let ((g (qsoc-geni0 *soc*)))
    (declare (type qcom-geni g))
    (loop
      (let ((ch (qgeni-tx-take g)))
        (declare (type u32 ch))
        (when (>= ch #x100) (return))
        (host-write-char (logand ch #xFF)))))
  nil)

(defun qcom-sync-irqs ()
  "Route ARM Generic Timer PPIs and SM8975 peripheral SPIs/ESPIs into the GICv3.1 and CPU."
  (let ((g (qsoc-gic *soc*))
        (tl (a64-timer-lines *cpu*)))
    (declare (type qcom-gic g) (type u32 tl))
    (qgic-ppi g 0 +ppi-cntps+ (logand tl 1))
    (qgic-ppi g 0 +ppi-cntp+  (ldb (byte 1 1) tl))
    (qgic-ppi g 0 +ppi-cntv+  (ldb (byte 1 2) tl))
    (qgic-ppi g 0 +ppi-cnthp+ (ldb (byte 1 3) tl))
    (qsoc-sync-irqs *soc*
                    (qcom-tlmm-spi) (qcom-geni0-spi) (qcom-kgsl-spi)
                    (qcom-ufs-espi) (qcom-rpmh-spi) (qcom-ipcc-spi) (qcom-pcie-spi))
    (setf (a64-irq *cpu*) (qgic-irq g 0)
          (a64-fiq *cpu*) (qgic-fiq g 0)))
  nil)

;;; ---- Minimal Flattened Device Tree (FDT v17) Header ------------------------------------------

(defun qcom-be32-wr (pa v)
  (declare (type u64 pa) (type u32 v))
  (when (qcom-ram-p pa 4)
    (qcom-ram-wr pa 1 (ldb (byte 8 24) v))
    (qcom-ram-wr (+ pa 1) 1 (ldb (byte 8 16) v))
    (qcom-ram-wr (+ pa 2) 1 (ldb (byte 8 8) v))
    (qcom-ram-wr (+ pa 3) 1 (ldb (byte 8 0) v)))
  nil)

(defun qcom-write-fdt (pa)
  "Write a minimal valid FDT v17 blob at physical address PA for ARM64 Linux boot."
  (declare (type u64 pa))
  ;; FDT header (40 bytes) + 16-byte empty mem_rsvmap + minimal root node (16 bytes)
  (qcom-zero-ram pa 128)
  (qcom-be32-wr (+ pa 0)  #xD00DFEED)        ; magic
  (qcom-be32-wr (+ pa 4)  72)                ; totalsize
  (qcom-be32-wr (+ pa 8)  56)                ; off_dt_struct
  (qcom-be32-wr (+ pa 12) 72)                ; off_dt_strings
  (qcom-be32-wr (+ pa 16) 40)                ; off_mem_rsvmap
  (qcom-be32-wr (+ pa 20) 17)                ; version
  (qcom-be32-wr (+ pa 24) 16)                ; last_comp_version
  (qcom-be32-wr (+ pa 28) 0)                 ; boot_cpuid_phys
  (qcom-be32-wr (+ pa 32) 0)                 ; size_dt_strings
  (qcom-be32-wr (+ pa 36) 16)                ; size_dt_struct
  ;; dt_struct: FDT_BEGIN_NODE "", FDT_END_NODE, FDT_END
  (qcom-be32-wr (+ pa 56) 1)
  (qcom-be32-wr (+ pa 60) 0)
  (qcom-be32-wr (+ pa 64) 2)
  (qcom-be32-wr (+ pa 68) 9)
  nil)

;;; ---- Image & UFS Media Loaders ---------------------------------------------------------------

(defun qcom-le64 (ea)
  (declare (type u32 ea))
  (logior (le32 ea) (ash (le32 (+ ea 4)) 32)))

(defun qcom-load-elf64 (buf size)
  (declare (type u32 buf size))
  (if (or (< size 64) (/= (le16 (+ buf 18)) +em-aarch64+))
      fmt-e-unsupported
      (let ((phoff (wrap 32 (qcom-le64 (+ buf 32))))
            (phent (le16 (+ buf 54)))
            (phnum (le16 (+ buf 56)))
            (entry (qcom-le64 (+ buf 24))))
        (declare (type u32 phoff phent phnum) (type u64 entry))
        (dotimes (i phnum)
          (let ((ph (+ buf phoff (* i phent))))
            (declare (type u32 ph))
            (when (= (le32 ph) 1)
              (let ((off (wrap 32 (qcom-le64 (+ ph 8))))
                    (pa (qcom-le64 (+ ph 24)))
                    (filesz (wrap 32 (qcom-le64 (+ ph 32))))
                    (memsz (wrap 32 (qcom-le64 (+ ph 40)))))
                (declare (type u32 off filesz memsz) (type u64 pa))
                (when (<= (+ off filesz) size)
                  (qcom-copy-ram pa (+ buf off) filesz)
                  (when (> memsz filesz)
                    (qcom-zero-ram (+ pa filesz) (- memsz filesz))))))))
        (setq *entry* entry
              *start-el* 3
              *image-linux* 0)
        fmt-ok)))

(defun qcom-attach-ufs (arg)
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4000)))
    (declare (type u32 p) (type s32 n))
    (if (or (<= n 0) (= (qufs-attach (qsoc-ufs *soc*) p (wrap 32 n)) 0))
        (progn (say 0 "qcom: UFS image cannot be opened") fmt-e-io)
        fmt-ok)))

(defun qcom-load-image (arg)
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4000))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type u32 p) (type s32 n h))
    (if (< h 0)
        (progn (say 0 "qcom: image cannot be opened") fmt-e-io)
        (let ((sz (host-file-size h)))
          (declare (type s64 sz))
          (if (or (<= sz 0) (> sz #x08000000))
              (progn (host-file-close h) (say 0 "qcom: invalid image size") fmt-e-format)
              (let ((buf (stage-alloc (wrap 32 sz))))
                (declare (type u32 buf))
                (if (/= (host-file-read h 0 buf (wrap 32 sz)) sz)
                    (progn (host-file-close h) fmt-e-io)
                    (progn
                      (host-file-close h)
                      (cond
                        ((and (>= sz 64) (= (le32 buf) +elf-magic+) (= (mem-read 8 (+ buf 4)) 2))
                         (qcom-load-elf64 buf (wrap 32 sz)))
                        ((and (>= sz 64) (= (le32 (+ buf #x38)) +arm64-magic+))
                         (let* ((toff (qcom-le64 (+ buf 8)))
                                (la (+ (qcom-ram-base) (if (= toff 0) (qcom-load-offset) toff))))
                           (declare (type u64 toff la))
                           (qcom-copy-ram la buf (wrap 32 sz))
                           (setq *entry* la
                                 *dtb-addr* (+ (qcom-ram-base) #x08000000)
                                 *start-el* 1
                                 *image-linux* 1)
                           (qcom-write-fdt *dtb-addr*)
                           fmt-ok))
                        (t
                         (let ((la (+ (qcom-ram-base) (qcom-load-offset))))
                           (declare (type u64 la))
                           (qcom-copy-ram la buf (wrap 32 sz))
                           (setq *entry* la
                                 *start-el* 3
                                 *image-linux* 0)
                           fmt-ok)))))))))))
