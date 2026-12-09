;;;; present.lisp - the raw present writer: a linear frame copied into a scanout buffer by the GPU's 2D engine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The stream is the one Mesa's turnip sends on the a830 for vkCmdCopyBufferToImage (its 2D engine's copy, r2d),
;;;; read from turnip's own capture on the POCO F8 Pro (FD_RD_DUMP, decoded by Mesa's cffdump; src/isa/adreno/
;;;; README.md, "The raw present"): first the context's state a 2D copy reads (thread control, the caches' and the
;;;; CCU's invalidates, SP_UPDATE_CNTL, the CCU's sysmem layout), then the copy with the caches cleaned and
;;;; invalidated around it. Every register by its name in the database (gen/regs.lisp), every value by its field.
;;;;
;;;;   (adreno-present-init k)          the context's state into the command buffer (bo 0): the dwords written
;;;;   (adreno-present-copy k at src src-pitch w h dst dst-pitch layout flag-pitch flag-size)
;;;;                                    a W x H RGBA8 copy from SRC (linear, SRC-PITCH bytes a row) to DST, laid
;;;;                                    out LAYOUT (+apr-linear+ or +apr-ubwc+: then DST is the buffer's start, the
;;;;                                    flag plane, and its colour plane at DST + FLAG-SIZE, ubwc.lisp's), the
;;;;                                    command buffer's dwords from AT: the dwords after it
;;;;
;;;; An a8xx only (the a830): an a6xx's CCU is another register (RB_CCU_CNTL) whose sysmem layout no capture gave
;;;; yet; another chip is refused, said. Proven on the F8 by Qualcomm's own Vulkan reading the AHB back
;;;; (tests/isa/adreno/presentrun.lisp and ahbcheck.c), at ten sizes, linear and UBWC.

(in-package :isa.adreno)

(defconstant +apr-linear+ 1)
(defconstant +apr-ubwc+ 2)

;; the build's chip, and the CCU's layout in sysmem mode, the model's (0: none known): turnip's config_sysmem
(defconstant +apr-chip+ (adreno-chip))
(defconstant +apr-ccu-color+ (getf (find-model (adreno-model)) :ccu-sysmem-color-offset 0))
(defconstant +apr-ccu-depth+ (getf (find-model (adreno-model)) :ccu-sysmem-depth-offset 0))

(declaim (type (unsigned-byte 32) *apr-at*))
(defparameter *apr-at* 0 "the next dword of the command buffer")

(defun apr-put (m v)
  "dword V at the command buffer's next dword (map M)"
  (declare (type (unsigned-byte 32) m v))
  (host-adreno-map-write32 m (* 4 *apr-at*) v)
  (setq *apr-at* (+ *apr-at* 1)))

(defun apr-reg (m reg v)
  "one register REG written with V"
  (declare (type (unsigned-byte 32) m reg v))
  (apr-put m (adreno-pkt4 reg 1))
  (apr-put m v))

(defun apr-reg64 (m reg v)
  "a 64-bit register pair from REG written with V"
  (declare (type (unsigned-byte 32) m reg) (type (unsigned-byte 64) v))
  (apr-put m (adreno-pkt4 reg 2))
  (apr-put m (ldb (byte 32 0) v))
  (apr-put m (ldb (byte 32 32) v)))

(defmacro apr-event (m name)
  "CP_EVENT_WRITE7 of event NAME, nothing written back"
  `(progn (apr-put ,m (adreno-pkt7 (adreno-op "CP_EVENT_WRITE7") 1))
          (apr-put ,m (adreno-reg-value (:packet "CP_EVENT_WRITE7" "0") :event ,name))))

(defun apr-wait-idle (m)
  "the memory writes, the GPU and the micro engine, idle"
  (declare (type (unsigned-byte 32) m))
  (apr-put m (adreno-pkt7 (adreno-op "CP_WAIT_MEM_WRITES") 0))
  (apr-put m (adreno-pkt7 (adreno-op "CP_WAIT_FOR_IDLE") 0))
  (apr-put m (adreno-pkt7 (adreno-op "CP_WAIT_FOR_ME") 0)))

(defun apr-caches (m)
  "the colour and depth CCU cleaned and invalidated, the caches cleaned and invalidated, the bindless state
   invalidated: what turnip puts around each 2D copy"
  (declare (type (unsigned-byte 32) m))
  (apr-event m "CCU_CLEAN_COLOR")
  (apr-event m "CCU_CLEAN_DEPTH")
  (apr-event m "CCU_INVALIDATE_COLOR")
  (apr-event m "CCU_INVALIDATE_DEPTH")
  (apr-event m "CACHE_CLEAN")
  (apr-event m "CACHE_INVALIDATE7")
  (apr-reg m (adreno-reg "SP_CS_BINDLESS_INVALIDATE") 1)
  (apr-reg m (adreno-reg "SP_GFX_BINDLESS_INVALIDATE") 1)
  (apr-wait-idle m))

(defun adreno-present-init (k)
  "the context's state a 2D copy reads, from the command buffer's dword 0 -> the dwords written, or 0 and why"
  (declare (type kmd k))
  (if (or (/= +apr-chip+ 8) (= +apr-ccu-color+ 0))
      (progn (host-write-string "adreno: the raw present describes the a8xx alone (the a830): this build's chip is A")
             (host-write-udec +apr-chip+) (host-write-string "XX") (host-newline) 0)
      (let ((m (aref (kmd-map k) 0)))
        (declare (type (unsigned-byte 32) m))
        (setq *apr-at* 0)
        (apr-put m (adreno-pkt7 (adreno-op "CP_THREAD_CONTROL") 1))
        (apr-put m (adreno-reg-value (:packet "CP_THREAD_CONTROL" "0") :thread "CP_SET_THREAD_BOTH"))
        (apr-event m "CCU_INVALIDATE_COLOR")
        (apr-event m "CCU_INVALIDATE_DEPTH")
        (apr-event m "LRZ_CACHE_INVALIDATE")
        (apr-event m "CACHE_INVALIDATE7")
        (apr-put m (adreno-pkt7 (adreno-op "CP_WAIT_FOR_IDLE") 0))
        (apr-reg m (adreno-reg "SP_UPDATE_CNTL")
                 (adreno-reg-value "SP_UPDATE_CNTL" :vs_state 1 :hs_state 1 :ds_state 1 :gs_state 1 :fs_state 1
                                   :cs_state 1))
        (apr-put m (adreno-pkt7 (adreno-op "CP_WAIT_FOR_IDLE") 0))
        ;; the CCU in sysmem mode, colour and depth each its whole size (the offsets in 4 KiB)
        (apr-reg m (adreno-reg "RB_CCU_CACHE_CNTL")
                 (adreno-reg-value "RB_CCU_CACHE_CNTL" :color_offset (ash +apr-ccu-color+ -12)
                                   :color_cache_size "CCU_CACHE_SIZE_FULL" :depth_offset (ash +apr-ccu-depth+ -12)
                                   :depth_cache_size "CCU_CACHE_SIZE_FULL"))
        *apr-at*)))

(defun adreno-present-copy (k at src src-pitch w h dst dst-pitch layout flag-pitch flag-size)
  "a W x H RGBA8 copy from SRC (linear, SRC-PITCH bytes a row) into DST laid out LAYOUT, the commands from the
   command buffer's dword AT -> the dword after them"
  (declare (type kmd k) (type (unsigned-byte 32) at src-pitch w h dst-pitch layout flag-pitch flag-size)
           (type (unsigned-byte 64) src dst))
  (let ((m (aref (kmd-map k) 0)) (ubwc (if (= layout +apr-ubwc+) 1 0)))
    (declare (type (unsigned-byte 32) m ubwc))
    (setq *apr-at* at)
    (apr-caches m)
    (apr-reg m (adreno-reg "RB_A2D_PIXEL_CNTL") 0)
    (apr-reg m (adreno-reg "RB_A2D_BLT_CNTL")
             (adreno-reg-value "RB_A2D_BLT_CNTL" :color_format "FMT6_8_8_8_8_UNORM" :mask 15 :ifmt "R2D_UNORM8"))
    (apr-reg m (adreno-reg "GRAS_A2D_BLT_CNTL")
             (adreno-reg-value "GRAS_A2D_BLT_CNTL" :color_format "FMT6_8_8_8_8_UNORM" :mask 15 :ifmt "R2D_UNORM8"))
    (apr-reg m (adreno-reg "TPL1_A2D_BLT_CNTL") (adreno-reg-value "TPL1_A2D_BLT_CNTL" :type "A6XX_TEX_2D"))
    (apr-reg m (adreno-reg "SP_A2D_OUTPUT_INFO")
             (adreno-reg-value "SP_A2D_OUTPUT_INFO" :ifmt_type "OUTPUT_IFMT_2D_FLOAT"
                               :color_format "FMT6_8_8_8_8_UNORM" :mask 15))
    ;; the destination: its colour plane (after the flag plane when UBWC), its pitch in 64 bytes
    (apr-put m (adreno-pkt4 (adreno-reg "RB_A2D_DEST_BUFFER_INFO") 4))
    (apr-put m (logior (adreno-reg-value "RB_A2D_DEST_BUFFER_INFO" :color_format "FMT6_8_8_8_8_UNORM"
                                         :color_swap "WZYX")
                       (if (= ubwc 1) (adreno-reg-value "RB_A2D_DEST_BUFFER_INFO" :tile_mode "TILE6_3" :flags 1) 0)))
    (let ((colour (+ dst (if (= ubwc 1) flag-size 0))))
      (declare (type (unsigned-byte 64) colour))
      (apr-put m (ldb (byte 32 0) colour))
      (apr-put m (ldb (byte 32 32) colour)))
    (apr-put m (ash dst-pitch -6))
    (when (= ubwc 1)
      ;; the flag plane: its pitch in 64 bytes; its array pitch the plane's size in dwords, in 128s (turnip's
      ;; ubwc_layer_size >> 2, then the field's own shift)
      (apr-put m (adreno-pkt4 (adreno-reg "RB_A2D_DEST_FLAG_BUFFER_BASE") 3))
      (apr-put m (ldb (byte 32 0) dst))
      (apr-put m (ldb (byte 32 32) dst))
      (apr-put m (adreno-reg-value "RB_A2D_DEST_FLAG_BUFFER_PITCH" :pitch (ash flag-pitch -6)
                                   :array_pitch (ash flag-size -9))))
    ;; the source: a linear buffer
    (apr-reg m (adreno-reg "TPL1_A2D_BLT_CNTL") (adreno-reg-value "TPL1_A2D_BLT_CNTL" :type "A6XX_TEX_IMG_BUFFER"))
    (apr-put m (adreno-pkt4 (adreno-reg "TPL1_A2D_SRC_TEXTURE_INFO") 5))
    (apr-put m (adreno-reg-value "TPL1_A2D_SRC_TEXTURE_INFO" :color_format "FMT6_8_8_8_8_UNORM" :unk20 1 :unk22 1))
    (apr-put m (adreno-reg-value "TPL1_A2D_SRC_TEXTURE_SIZE" :width w :height h))
    (apr-put m (ldb (byte 32 0) src))
    (apr-put m (ldb (byte 32 32) src))
    (apr-put m (adreno-reg-value "TPL1_A2D_SRC_TEXTURE_PITCH" :pitch src-pitch))
    (apr-put m (adreno-pkt4 (adreno-reg "GRAS_A2D_DEST_TL") 2))
    (apr-put m 0)
    (apr-put m (adreno-reg-value "GRAS_A2D_DEST_BR" :x (- w 1) :y (- h 1)))
    ;; the source rectangle, in 1/256 pixels
    (apr-put m (adreno-pkt4 (adreno-reg "GRAS_A2D_SRC_XMIN") 4))
    (apr-put m 0)
    (apr-put m (ash (- w 1) 8))
    (apr-put m 0)
    (apr-put m (ash (- h 1) 8))
    (apr-put m (adreno-pkt7 (adreno-op "CP_BLIT") 1))
    (apr-put m (adreno-reg-value (:packet "CP_BLIT" "0") :op "BLIT_OP_SCALE"))
    ;; the copy's writes out of the CCU before the display reads them
    (apr-caches m)
    *apr-at*))
