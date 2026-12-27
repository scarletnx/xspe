;;;; dc.lisp - Tegra's display controller (DC): windows A-D on assembly and active registers, composed each frame.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A scanout (src/dev/video/fb) with Tegra's registers, as [HEKATE]
;;;; bdk/display/di.h and di.c and [LINUXDC] drivers/gpu/drm/tegra/dc.h,
;;;; dc.c and plane.c use them (the T210 TRM "Display Controller" was read
;;;; only for its sync points, [T210TRM] 24.5.6 and 24.6: the rest is from
;;;; [HEKATE] and [LINUXDC] unless marked *unverified*). Registers are
;;;; numbered by word (byte offset / 4):
;;;;
;;;;   032h DISPLAY_COMMAND: the mode (6:5): stop, continuous (C_DISPLAY),
;;;;        on demand (NC_DISPLAY)
;;;;   037h INT_STATUS (write one to clear): FRAME_END (1), V_BLANK (2), set
;;;;        at each frame whatever the mask (a driver polls them)
;;;;   039h INT_ENABLE: the bits that raise the interrupt line
;;;;   041h STATE_CONTROL: GENERAL_ACT_REQ (0), WIN_A-D_ACT_REQ (1-4): a
;;;;        window's assembly registers become its active ones; the
;;;;        requests clear themselves (here at once, not at the next frame)
;;;;   042h DISPLAY_WINDOW_HEADER: the windows (A-D, bits 4-7) that the
;;;;        window registers 700h-8FFh write to and (the first) read from
;;;;   409h DC_DISP_ACTIVE: panel active V (28:16) and H (12:0) ([LINUXDC] dc.c)
;;;;   4E4h DC_DISP_BLEND_BACKGROUND_COLOR: A (31:24), B (23:16), G (15:8),
;;;;        R (7:0) ([LINUXDC] dc.h)
;;;;   700h WIN_OPTIONS: H_DIRECTION (0), V_DIRECTION (2), SCAN_COLUMN (4,
;;;;        column-major scan for 90-degree panel rotation; not named in
;;;;        [LINUXDC] dc.h, *unverified*), WIN_ENABLE (30)
;;;;   703h COLOR_DEPTH (6:0); 704h POSITION: V (28:16), H (12:0);
;;;;   705h SIZE: V (28:16), H (12:0);
;;;;   706h PRESCALED_SIZE: V (28:16), H in bytes (14:0);
;;;;   707h, 708h H/V_INITIAL_DDA (4.12 fixed point);
;;;;   709h DDA_INC: V (31:16), H (15:0) (4.12 fixed point);
;;;;   70Ah LINE_STRIDE (15:0);
;;;;   716h BLEND_LAYER_CONTROL: COLOR_KEY (26:25), BLEND_BYPASS (24),
;;;;        K2 (23:16), K1 (15:8), WINDOW_LAYER_DEPTH (7:0; smaller is in
;;;;        front: [LINUXDC] dc.c programs 255 - zpos);
;;;;   717h, 718h BLEND_MATCH_SELECT, BLEND_NOMATCH_SELECT: DST_ALPHA (15:12),
;;;;        SRC_ALPHA (11:8), DST_COLOR (7:4), SRC_COLOR (3:0);
;;;;   800h, 80Dh WINBUF_START_ADDR, _HI;
;;;;   806h, 808h WINBUF_ADDR_H_OFFSET (bytes), _V_OFFSET (rows);
;;;;   80Bh WINBUF_SURFACE_KIND: kind (1:0: 0 pitch, 1 tiled, 2 block linear),
;;;;        BLOCK_HEIGHT (6:4: log2 of a block's height in GOBs).
;;;;
;;;; All enabled active windows (A-D) compose onto the panel in back-to-front
;;;; order of WINDOW_LAYER_DEPTH (larger depth behind; equal depths place the
;;;; lower window index on top, *unverified against T210 TRM*). The panel size
;;;; is DC_DISP_ACTIVE when non-zero, else the bounding extent of enabled
;;;; windows (keeping the single-window tests working when DC_DISP_ACTIVE is
;;;; left at 0). Window depths supported: B8G8R8A8 (0Ch), R8G8B8A8 (0Dh),
;;;; B5G6R5 (06h); any other depth shows nothing and is refused once.
;;;;
;;;; Scaling uses nearest-neighbour sampling from the 4.12 DDA accumulator
;;;; (H/V_INITIAL_DDA + dst * DDA_INC, rounded to nearest and clamped to
;;;; PRESCALED_SIZE); the 6-tap horizontal and 2-tap vertical filter
;;;; coefficients (DC_WIN_H_FILTER_P, DC_WIN_V_FILTER_P) are not applied.
;;;;
;;;; Not modelled from public sources:
;;;;   * Tegra20/30 legacy blending (70Fh-713h: T210 sets has_legacy_blending
;;;;     = false in [LINUXDC] dc.c and uses 716h-718h instead);
;;;;   * colour-key matching (COLOR_KEY_SRC/DST in 716h bits 26:25 and
;;;;     DC_DISP_COLOR_KEY0/1_* 436h-439h) and DC_WIN_BLEND_ALPHA_1BIT (719h,
;;;;     bitfields absent from [LINUXDC] dc.h): blending always reads
;;;;     DC_WIN_BLEND_NOMATCH_SELECT (718h);
;;;;   * legacy TILED surface kind (80Bh = 1, refused once), YUV/CSC/byte-swap
;;;;     (701h, 611h-618h), and the hardware cursor plane (43Ch-441h, 4F1h).
;;;;
;;;; DC_CMD_GENERAL_INCR_SYNCPT (000h; [T210TRM] 24.6.1): INDX (7:0) is
;;;; returned to host1x when COND (15:8) is met ([T210TRM] 24.5.6, the
;;;; GENERAL client): 0 IMMEDIATE, 1 OP_DONE and 2 RD_DONE ("same as
;;;; IMMEDIATE") at once; 3 REG_WR_SAFE when all earlier GENERAL
;;;; activations have happened, and 4 HSPI when the HSPI registers are safe
;;;; to program: here at once, because an activation completes at once
;;;; and no HSPI transfer is described; 5 FRAME_DONE at the next frame's
;;;; end; 7 FRAME_START at the next frame's start, which is the same time
;;;; here (the machine's frame has no blanking; the maintainer chose this,
;;;; *(unverified)*); both wait while the display is stopped. 6 VPULSE3
;;;; (the next V pulse 3 edge: the frame's line timing is not described)
;;;; and 8-31 (COND_8 ... COND_31, no meaning given) are refused. The
;;;; waiting increments are a FIFO ([T210TRM] 24.6.2: a full FIFO stalls
;;;; the host interface, or with NO_STALL drops the method and sets
;;;; INCR_SYNCPT_ERROR's bit); its depth is not in the TRM: past 16
;;;; waiting increments a write is refused.
;;;; DC_CMD_WIN_A_INCR_SYNCPT (008h), WIN_B's (010h) and WIN_C's (018h;
;;;; [LINUXDC]) are the windows' own: the same conditions here, REG_WR_SAFE
;;;; at once since an activation is *(unverified: that the numbers mean the
;;;; same for a window)*. Their increments wait in the one FIFO.
;;;;
;;;; The DC is a client of the MC's SMMU (its ASID register MC_SMMU_DC_ASID,
;;;; 240h: [AMS] tegra_mc.hpp; Horizon's kernel attaches DeviceName_Dc to
;;;; it, kern_k_device_page_table.cpp): WINBUF_START_ADDR is a device
;;;; address while the SMMU translates the client. TDC-PREPARE resolves all
;;;; active windows once per frame into run-only arrays; TDC-PIXEL and the
;;;; pixel loops (TDC-HASH, BPMP-SHOW) make no global or array stores so
;;;; ctil's DEFINE-PAGED pass on TMC-TRANSLATE (mc.lisp) translates each
;;;; 4 KiB page once per frame (docs/ctil.md, "Calls once for each page").

(in-package :dev.soc.tegra)

(defconstant +dc-win-words+ #x200)          ; registers 700h-8FFh of a window
(defconstant +dc-max-wins+ 4)               ; windows A, B, C, D

;; Display registers (word offsets; [LINUXDC] dc.h)
(defconstant +dc-reg-disp-active+ #x409)    ; DC_DISP_ACTIVE: V (28:16), H (12:0)
(defconstant +dc-reg-bg-color+ #x4E4)       ; DC_DISP_BLEND_BACKGROUND_COLOR: A:B:G:R

;; Window registers (word offsets; [LINUXDC] dc.h)
(defconstant +dc-win-options+ #x700)        ; DC_WIN_WIN_OPTIONS
(defconstant +dc-win-color-depth+ #x703)    ; DC_WIN_COLOR_DEPTH
(defconstant +dc-win-position+ #x704)       ; DC_WIN_POSITION
(defconstant +dc-win-size+ #x705)           ; DC_WIN_SIZE
(defconstant +dc-win-prescaled+ #x706)      ; DC_WIN_PRESCALED_SIZE
(defconstant +dc-win-h-init-dda+ #x707)     ; DC_WIN_H_INITIAL_DDA
(defconstant +dc-win-v-init-dda+ #x708)     ; DC_WIN_V_INITIAL_DDA
(defconstant +dc-win-dda-inc+ #x709)        ; DC_WIN_DDA_INC
(defconstant +dc-win-line-stride+ #x70A)    ; DC_WIN_LINE_STRIDE
(defconstant +dc-win-blend-ctrl+ #x716)     ; DC_WIN_BLEND_LAYER_CONTROL
(defconstant +dc-win-blend-match+ #x717)    ; DC_WIN_BLEND_MATCH_SELECT
(defconstant +dc-win-blend-nomatch+ #x718)  ; DC_WIN_BLEND_NOMATCH_SELECT
(defconstant +dc-winbuf-start+ #x800)       ; DC_WINBUF_START_ADDR
(defconstant +dc-winbuf-h-off+ #x806)       ; DC_WINBUF_ADDR_H_OFFSET
(defconstant +dc-winbuf-v-off+ #x808)       ; DC_WINBUF_ADDR_V_OFFSET
(defconstant +dc-winbuf-kind+ #x80B)        ; DC_WINBUF_SURFACE_KIND
(defconstant +dc-winbuf-start-hi+ #x80D)    ; DC_WINBUF_START_ADDR_HI

;; DC_WIN_WIN_OPTIONS bits ([LINUXDC] dc.h; SCAN_COLUMN bit 4 per T210 hardware)
(defconstant +dc-opt-h-dir+ 0)              ; H_DIRECTION (1 << 0)
(defconstant +dc-opt-v-dir+ 2)              ; V_DIRECTION (1 << 2)
(defconstant +dc-opt-scan-col+ 4)           ; SCAN_COLUMN (1 << 4)
(defconstant +dc-opt-enable+ 30)            ; WIN_ENABLE (1 << 30)

;; DC_WINBUF_SURFACE_KIND values ([LINUXDC] dc.h)
(defconstant +dc-kind-pitch+ 0)             ; DC_WINBUF_SURFACE_KIND_PITCH
(defconstant +dc-kind-tiled+ 1)             ; DC_WINBUF_SURFACE_KIND_TILED
(defconstant +dc-kind-block+ 2)             ; DC_WINBUF_SURFACE_KIND_BLOCK
(defconstant +dc-block-height-max+ 5)       ; at most 32 GOBs per block (2^5)

;; 4.12 fixed-point DDA constants ([LINUXDC] dc.c compute_dda_inc)
(defconstant +dc-dda-shift+ 12)
(defconstant +dc-dda-one+ #x1000)           ; 1.0 in 4.12 fixed point
(defconstant +dc-dda-half+ #x800)           ; 0.5 for nearest-neighbour rounding

;; DC_WIN_BLEND_LAYER_CONTROL and factor codes ([LINUXDC] dc.h)
(defconstant +dc-blend-bypass-bit+ 24)      ; BLEND_BYPASS (1 << 24)
(defconstant +dc-fsc-zero+ 0)               ; BLEND_FACTOR_SRC_COLOR_ZERO
(defconstant +dc-fsc-one+ 1)                ; BLEND_FACTOR_SRC_COLOR_ONE
(defconstant +dc-fsc-k1+ 2)                 ; BLEND_FACTOR_SRC_COLOR_K1
(defconstant +dc-fsc-k1-dst+ 3)             ; BLEND_FACTOR_SRC_COLOR_K1_TIMES_DST
(defconstant +dc-fsc-neg-k1-dst+ 4)         ; BLEND_FACTOR_SRC_COLOR_NEG_K1_TIMES_DST
(defconstant +dc-fsc-k1-src+ 5)             ; BLEND_FACTOR_SRC_COLOR_K1_TIMES_SRC
(defconstant +dc-fdc-zero+ 0)               ; BLEND_FACTOR_DST_COLOR_ZERO
(defconstant +dc-fdc-one+ 1)                ; BLEND_FACTOR_DST_COLOR_ONE
(defconstant +dc-fdc-k1+ 2)                 ; BLEND_FACTOR_DST_COLOR_K1
(defconstant +dc-fdc-k2+ 3)                 ; BLEND_FACTOR_DST_COLOR_K2
(defconstant +dc-fdc-k1-dst+ 4)             ; BLEND_FACTOR_DST_COLOR_K1_TIMES_DST
(defconstant +dc-fdc-neg-k1-dst+ 5)         ; BLEND_FACTOR_DST_COLOR_NEG_K1_TIMES_DST
(defconstant +dc-fdc-neg-k1-src+ 6)         ; BLEND_FACTOR_DST_COLOR_NEG_K1_TIMES_SRC
(defconstant +dc-fdc-neg-k1+ 7)             ; BLEND_FACTOR_DST_COLOR_NEG_K1
(defconstant +dc-fsa-zero+ 0)               ; BLEND_FACTOR_SRC_ALPHA_ZERO
(defconstant +dc-fsa-k1+ 1)                 ; BLEND_FACTOR_SRC_ALPHA_K1
(defconstant +dc-fsa-k2+ 2)                 ; BLEND_FACTOR_SRC_ALPHA_K2
(defconstant +dc-fsa-neg-k1-dst+ 3)         ; BLEND_FACTOR_SRC_ALPHA_NEG_K1_TIMES_DST
(defconstant +dc-fda-zero+ 0)               ; BLEND_FACTOR_DST_ALPHA_ZERO
(defconstant +dc-fda-one+ 1)                ; BLEND_FACTOR_DST_ALPHA_ONE
(defconstant +dc-fda-neg-k1-src+ 2)         ; BLEND_FACTOR_DST_ALPHA_NEG_K1_TIMES_SRC
(defconstant +dc-fda-k2+ 3)                 ; BLEND_FACTOR_DST_ALPHA_K2

;; Resolved blend modes (classified once per frame in TDC-PREPARE)
(defconstant +dc-bmode-opaque+ 0)           ; out = src (bypass or opaque replace)
(defconstant +dc-bmode-src-over+ 1)         ; non-premultiplied src-over with K1=K2=255
(defconstant +dc-bmode-premult+ 2)          ; premultiplied src-over with K1=K2=255
(defconstant +dc-bmode-general+ 3)          ; general 4-factor blend

;; Resolved window flags in *TDC-P-FLAGS*
(defconstant +dc-pf-h-dir+ 1)               ; H_DIRECTION decrement
(defconstant +dc-pf-v-dir+ 2)               ; V_DIRECTION decrement
(defconstant +dc-pf-scan-col+ 4)            ; SCAN_COLUMN transpose
(defconstant +dc-pf-block+ 8)               ; block-linear GOB surface
(defconstant +dc-pf-unscaled+ 16)           ; 1:1 unscaled (uh=dx, uv=dy)

(defstruct (tegra-dc (:include fb) (:conc-name tdc-))
  (asm (make-array (* 4 #x200) :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))       ; each window's assembly registers
  (act (make-array (* 4 #x200) :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))       ; and its active ones
  (spt (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))         ; the GENERAL increments that wait for a frame: INDX
  (spt-n 0 :type (unsigned-byte 32)))                    ; how many wait

(defmacro tdc-r (d n) `(dev-reg ,d (* 4 ,n)))

(defun tdc-first-window (d)
  "the first window the header selects, 0 (A) when none"
  (declare (type tegra-dc d))
  (let ((h (ldb (byte 4 4) (tdc-r d #x42))))
    (cond ((logbitp 0 h) 0) ((logbitp 1 h) 1) ((logbitp 2 h) 2) ((logbitp 3 h) 3) (t 0))))

(defun tdc-active (d w n)
  "window W's active register N"
  (declare (type tegra-dc d) (type u32 w n))
  (aref (tdc-act d) (+ (* w +dc-win-words+) (- n #x700))))

(defun tdc-depth-format (depth)
  "DC_WIN_COLOR_DEPTH value DEPTH -> +FB-*+ format code, or 0 when unsupported"
  (declare (type u32 depth))
  (cond ((= depth #x0C) +fb-argb8888+)
        ((= depth #x0D) +fb-abgr8888+)
        ((= depth #x06) +fb-rgb565+)
        (t 0)))

(defun tdc-win-addr (d w)
  "window W's 40-bit active buffer start address (WINBUF_START_ADDR_HI:WINBUF_START_ADDR)"
  (declare (type tegra-dc d) (type u32 w))
  (logior (ash (the u64 (ldb (byte 8 0) (tdc-active d w +dc-winbuf-start-hi+))) 32)
          (the u64 (tdc-active d w +dc-winbuf-start+))))

(defun tdc-scanout-window (d)
  "first active window 0..3 with WIN_ENABLE (bit 30) set, or 0 if none"
  (declare (type tegra-dc d))
  (cond ((logbitp +dc-opt-enable+ (tdc-active d 0 +dc-win-options+)) 0)
        ((logbitp +dc-opt-enable+ (tdc-active d 1 +dc-win-options+)) 1)
        ((logbitp +dc-opt-enable+ (tdc-active d 2 +dc-win-options+)) 2)
        ((logbitp +dc-opt-enable+ (tdc-active d 3 +dc-win-options+)) 3)
        (t 0)))

(defun tdc-scanout (d)
  "update inherited FB summary fields from active windows A-D and DC_DISP_ACTIVE; refuse unsupported depths or kinds once"
  (declare (type tegra-dc d))
  (let ((first-valid +dc-max-wins+)
        (max-w 0)
        (max-h 0)
        (valid-n 0))
    (declare (type u32 first-valid max-w max-h valid-n))
    (dotimes (w +dc-max-wins+)
      (let ((opts (tdc-active d w +dc-win-options+)))
        (declare (type u32 opts))
        (when (logbitp +dc-opt-enable+ opts)
          (let* ((depth (ldb (byte 7 0) (tdc-active d w +dc-win-color-depth+)))
                 (fmt (tdc-depth-format depth))
                 (kind (logand (tdc-active d w +dc-winbuf-kind+) 3))
                 (pos (tdc-active d w +dc-win-position+))
                 (size (tdc-active d w +dc-win-size+))
                 (ww (ldb (byte 13 0) size))
                 (wh (ldb (byte 13 16) size)))
            (declare (type u32 depth fmt kind pos size ww wh))
            (when (= fmt 0)
              (dev-refuse d 0 "tegra dc: a colour depth other than B8G8R8A8, R8G8B8A8, B5G6R5 is not shown"))
            (when (and (/= kind +dc-kind-pitch+) (/= kind +dc-kind-block+))
              (dev-refuse d 3 "tegra dc: surface kind other than pitch or block linear is not shown"))
            (when (and (= kind +dc-kind-block+)
                       (> (ldb (byte 3 4) (tdc-active d w +dc-winbuf-kind+)) +dc-block-height-max+))
              (dev-refuse d 4 "tegra dc: a block of more than 32 GOBs is shown as one of 32"))
            (let ((ctrl (tdc-active d w +dc-win-blend-ctrl+)))
              (declare (type u32 ctrl))
              (when (and (not (logbitp +dc-blend-bypass-bit+ ctrl)) (/= (ldb (byte 2 25) ctrl) 0))
                (dev-refuse d 5 "tegra dc: a window's colour key is not compared: every pixel blends as one that does not match")))
            (when (and (/= fmt 0) (or (= kind +dc-kind-pitch+) (= kind +dc-kind-block+)) (> ww 0) (> wh 0))
              (when (= first-valid +dc-max-wins+)
                (setq first-valid w))
              (setq valid-n (+ valid-n 1))
              (let ((ex (+ (ldb (byte 13 0) pos) ww))
                    (ey (+ (ldb (byte 13 16) pos) wh)))
                (declare (type u32 ex ey))
                (when (> ex max-w) (setq max-w ex))
                (when (> ey max-h) (setq max-h ey))))))))
    (let* ((w (if (< first-valid +dc-max-wins+) first-valid (tdc-scanout-window d)))
           (opts (tdc-active d w +dc-win-options+))
           (stride (ldb (byte 16 0) (tdc-active d w +dc-win-line-stride+)))
           (depth (ldb (byte 7 0) (tdc-active d w +dc-win-color-depth+)))
           (fmt (tdc-depth-format depth))
           (kind (logand (tdc-active d w +dc-winbuf-kind+) 3))
           (base (tdc-win-addr d w))
           (plain-p (and (= kind +dc-kind-pitch+)
                         (not (logbitp +dc-opt-h-dir+ opts))
                         (not (logbitp +dc-opt-v-dir+ opts))
                         (not (logbitp +dc-opt-scan-col+ opts))))
           (active (tdc-r d +dc-reg-disp-active+))
           (act-w (ldb (byte 13 0) active))
           (act-h (ldb (byte 13 16) active)))
      (declare (type u32 w opts stride depth fmt kind active act-w act-h) (type u64 base))
      (setf (fb-addr d) (if plain-p
                            (wrap 64 (+ base (the u64 (tdc-active d w +dc-winbuf-h-off+))
                                        (* (the u64 stride) (the u64 (tdc-active d w +dc-winbuf-v-off+)))))
                            base)
            (fb-width d) (if (and (> act-w 0) (> act-h 0)) act-w max-w)
            (fb-height d) (if (and (> act-w 0) (> act-h 0)) act-h max-h)
            (fb-stride d) stride
            (fb-format d) fmt
            ;; C_DISPLAY (1) or NC_DISPLAY (2) enables scanout ([T210TRM] 24.6; NC one-shot UNVERIFIED)
            (fb-enabled d) (if (and (> valid-n 0) (/= (ldb (byte 2 5) (tdc-r d #x32)) 0)) 1 0))))
  nil)

(defun tdc-reset (d)
  (declare (type tegra-dc d))
  (dev-reset d)
  (dotimes (i (* 4 +dc-win-words+)) (setf (aref (tdc-asm d) i) 0 (aref (tdc-act d) i) 0))
  (dotimes (i 16) (setf (aref (tdc-spt d) i) 0))
  (setf (tdc-spt-n d) 0 (fb-frames d) 0 (fb-enabled d) 0)
  (tdc-scanout d))

(defun tdc-update-irq (d)
  (declare (type tegra-dc d))
  (setf (dev-irq d) (if (/= 0 (logand (tdc-r d #x37) (tdc-r d #x39))) 1 0))
  nil)

;;; ---- the registers -----------------------------------------------------------------------
;;; A window's registers, words 700h-8FFh, are those of the windows that the header selects; the words A00h-FFFh
;;; show windows A, B and C directly (UNVERIFIED), of each 200h words the ones from 180h (700h on) and 1C0h (800h on)

(defun tdc-window-word (d k)
  "window register word K (windows of +DC-WIN-WORDS+ each) as CMD_STATE_ACCESS reads it: active with
   READ_MUX_ACTIVE_MODE (bit 1), else assembly"
  (declare (type tegra-dc d) (type u32 k))
  (if (= (logand (tdc-r d #x40) 2) 2) (aref (tdc-act d) k) (aref (tdc-asm d) k)))

(defun tdc-window-write (d k v mask)
  "assembly register word K written"
  (declare (type tegra-dc d) (type u32 k v mask))
  (setf (aref (tdc-asm d) k) (dev-merge (aref (tdc-asm d) k) v mask))
  nil)

(defun tdc-selected-write (d i v mask)
  "window register I written through the header: every window that it selects"
  (declare (type tegra-dc d) (type u32 i v mask))
  (let ((h (ldb (byte 4 4) (tdc-r d #x42))))
    (dotimes (w 4)
      (when (logbitp w h) (tdc-window-write d (+ (* w +dc-win-words+) i) v mask))))
  nil)

(defun tdc-syncpt-soft-reset (d)
  "SYNCPT_SOFT_RESET: the waiting increments are dropped (UNVERIFIED)"
  (declare (type tegra-dc d))
  (setf (tdc-spt-n d) 0)
  (dotimes (i 16) (setf (aref (tdc-spt d) i) 0))
  nil)

(defun tdc-state-control (d w)
  "CMD_STATE_CONTROL written: the activation requests of W's windows taken at once, and the surface seen again"
  (declare (type tegra-dc d) (type u32 w))
  (dotimes (k 4)
    (when (logbitp (+ k 1) w)
      (dotimes (i +dc-win-words+)
        (setf (aref (tdc-act d) (+ (* k +dc-win-words+) i)) (aref (tdc-asm d) (+ (* k +dc-win-words+) i))))))
  ;; the requests read 0, the update bits stay
  (setf (tdc-r d #x41) (logand w (lognot #x9F)))
  (tdc-scanout d))

(defun tdc-scanout-changed (d)
  (declare (type tegra-dc d))
  (tdc-scanout d)
  (tdc-update-irq d))

;; the other offsets are kept and no more (DEV-REG)
(defdevice tdc :size #x40000 :width 32 :lanes t :state (tegra-dc d :declared t)
  :rest (dev-read d off)
  :rest-write ((dev-store d off v mask)))

(defdevreg tdc general-syncpt-cntrl #x04 :place (tdc-r d #x01) :keep #xFFFFFFFE
  :write ((when (logbitp 0 written) (tdc-syncpt-soft-reset d))))
(defdevreg tdc general-syncpt-error #x08 :place (tdc-r d #x02) :fields ((latched 0 32 :w1c)))
(defdevreg tdc win-a-syncpt-error   #x28 :place (tdc-r d #x0A) :fields ((latched 0 32 :w1c)))
(defdevreg tdc win-b-syncpt-error   #x48 :place (tdc-r d #x12) :fields ((latched 0 32 :w1c)))
(defdevreg tdc win-c-syncpt-error   #x68 :place (tdc-r d #x1A) :fields ((latched 0 32 :w1c)))
(defdevreg tdc display-command      #xC8 :place (tdc-r d #x32) :write ((tdc-scanout-changed d)))
(defdevreg tdc int-status           #xDC :place (tdc-r d #x37) :fields ((latched 0 32 :w1c))
  :write ((tdc-update-irq d)))
(defdevreg tdc int-enable           #xE4 :place (tdc-r d #x39) :write ((tdc-scanout-changed d)))
(defdevreg tdc state-control        #x104 :keep 0 :read (tdc-r d #x41) :write ((tdc-state-control d written)))
(defdevreg tdc disp-active          #x1024 :place (tdc-r d +dc-reg-disp-active+) :write ((tdc-scanout d)))
(defdevreg tdc window               (#x1C00 :count 512) :keep 0
  :read (tdc-window-word d (+ (* (tdc-first-window d) +dc-win-words+) i))
  :write ((tdc-selected-write d i written mask)))
(defdevreg tdc direct-options       (#x2E00 :count (26 3) :stride (4 #x800)) :keep 0
  :read (tdc-window-word d (+ (* i1 +dc-win-words+) i0))
  :write ((tdc-window-write d (+ (* i1 +dc-win-words+) i0) written mask)))
(defdevreg tdc direct-surface       (#x2F00 :count (58 3) :stride (4 #x800)) :keep 0
  :read (tdc-window-word d (+ (* i1 +dc-win-words+) #x100 i0))
  :write ((tdc-window-write d (+ (* i1 +dc-win-words+) #x100 i0) written mask)))

(define-device-access tdc :read tdc-read :write tdc-write)

(defun tdc-frame (d)
  "a frame's end: counted while the display runs, FRAME_END and V_BLANK latched; NC_DISPLAY stops after one frame (UNVERIFIED)"
  (declare (type tegra-dc d))
  (let ((mode (ldb (byte 2 5) (tdc-r d #x32))))
    (when (/= mode 0)
      (setf (fb-frames d) (+ (fb-frames d) 1))
      (setf (tdc-r d #x37) (logior (tdc-r d #x37) #x6))
      (when (= mode 2)
        (setf (tdc-r d #x32) (logand (tdc-r d #x32) (lognot #x60)))
        (tdc-scanout d))
      (tdc-update-irq d)))
  nil)

(defconstant +dc-no-syncpt+ #x100)

(defun tdc-general-syncpt (d v)
  "a write V of DC_CMD_GENERAL_INCR_SYNCPT: the sync point to increment now, or +DC-NO-SYNCPT+ when it waits for
   a frame or its condition is refused (UNVERIFIED: VPULSE3 mid-frame line timing is approximated at frame boundary)"
  (declare (type tegra-dc d) (type u32 v))
  (let ((c (ldb (byte 8 8) v)) (i (ldb (byte 8 0) v)))
    (cond ((<= c 4) i)
          ((or (= c 5) (= c 6) (= c 7))
           (if (< (tdc-spt-n d) 16)
               (progn (setf (aref (tdc-spt d) (tdc-spt-n d)) i (tdc-spt-n d) (+ (tdc-spt-n d) 1)) +dc-no-syncpt+)
               (progn (dev-refuse d 2 "tegra dc: more than 16 GENERAL_INCR_SYNCPT increments wait for a frame:"
                                  " the FIFO's depth is not in the TRM (no increment)")
                      +dc-no-syncpt+)))
          (t (dev-refuse d 1 "tegra dc: GENERAL_INCR_SYNCPT condition " (udec c)
                         " refused: the TRM gives it no meaning (no increment)")
             +dc-no-syncpt+))))

(defun tdc-frame-syncpt (d k)
  "the Kth increment that waits for a frame (FRAME_DONE, VPULSE3, FRAME_START); call it for K below TDC-SPT-N at a
   frame while the display runs, then TDC-FRAME-SYNCPT-DONE"
  (declare (type tegra-dc d) (type u32 k))
  (aref (tdc-spt d) k))

(defun tdc-frame-syncpt-done (d)
  (declare (type tegra-dc d))
  (setf (tdc-spt-n d) 0)
  nil)

;;; ---- per-frame resolved window plan and multi-window composition -------------------------
;;;
;;; Resolved once per frame by TDC-PREPARE into run-only variables (outside save states so
;;; struct TEGRA-DC's saved layout stays unchanged). TDC-PIXEL reads these arrays with no
;;; stores so ctil's DEFINE-PAGED pass on TMC-TRANSLATE wraps the frame's pixel loops in a
;;; 1024-entry 4 KiB page translation cache.

(defconstant +dc-asid-reg+ #x240)           ; MC_SMMU_DC_ASID

(declaim (type u32 *tdc-p-n* *tdc-p-bg* *tdc-p-opaque-base* *tdc-p-fast-lin*
               *tdc-p-lin-fmt* *tdc-p-lin-bpp* *tdc-p-lin-stride*)
         (type u64 *tdc-p-lin-base*)
         (type (simple-array u64 (4)) *tdc-p-addr*)
         (type (simple-array u32 (4)) *tdc-p-fmt* *tdc-p-bpp* *tdc-p-px0* *tdc-p-py0*
               *tdc-p-px1* *tdc-p-py1* *tdc-p-srcw* *tdc-p-srch* *tdc-p-hinit* *tdc-p-vinit*
               *tdc-p-hinc* *tdc-p-vinc* *tdc-p-stride* *tdc-p-hoff* *tdc-p-voff*
               *tdc-p-flags* *tdc-p-bh* *tdc-p-bmode* *tdc-p-k1* *tdc-p-k2* *tdc-p-sel*
               *tdc-p-depth* *tdc-p-wid*))

(defparameter *tdc-p-n* 0)
(defparameter *tdc-p-bg* 0)
(defparameter *tdc-p-opaque-base* 0)
(defparameter *tdc-p-fast-lin* 0)
(defparameter *tdc-p-lin-base* 0)
(defparameter *tdc-p-lin-fmt* 0)
(defparameter *tdc-p-lin-bpp* 4)
(defparameter *tdc-p-lin-stride* 0)

(defparameter *tdc-p-addr*   (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *tdc-p-fmt*    (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-bpp*    (make-array 4 :element-type 'u32 :initial-element 4))
(defparameter *tdc-p-px0*    (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-py0*    (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-px1*    (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-py1*    (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-srcw*   (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-srch*   (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-hinit*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-vinit*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-hinc*   (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-vinc*   (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-stride* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-hoff*   (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-voff*   (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-flags*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-bh*     (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-bmode*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-k1*     (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-k2*     (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-sel*    (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-depth*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *tdc-p-wid*    (make-array 4 :element-type 'u32 :initial-element 0))

(define-run-variables
  *tdc-p-n* *tdc-p-bg* *tdc-p-opaque-base* *tdc-p-fast-lin*
  *tdc-p-lin-base* *tdc-p-lin-fmt* *tdc-p-lin-bpp* *tdc-p-lin-stride*
  *tdc-p-addr* *tdc-p-fmt* *tdc-p-bpp* *tdc-p-px0* *tdc-p-py0*
  *tdc-p-px1* *tdc-p-py1* *tdc-p-srcw* *tdc-p-srch* *tdc-p-hinit* *tdc-p-vinit*
  *tdc-p-hinc* *tdc-p-vinc* *tdc-p-stride* *tdc-p-hoff* *tdc-p-voff*
  *tdc-p-flags* *tdc-p-bh* *tdc-p-bmode* *tdc-p-k1* *tdc-p-k2* *tdc-p-sel*
  *tdc-p-depth* *tdc-p-wid*)

(defun tdc-plan-copy-slot (dst src)
  "copy resolved window slot SRC to DST"
  (declare (type u32 dst src))
  (setf (aref *tdc-p-addr* dst)   (aref *tdc-p-addr* src)
        (aref *tdc-p-fmt* dst)    (aref *tdc-p-fmt* src)
        (aref *tdc-p-bpp* dst)    (aref *tdc-p-bpp* src)
        (aref *tdc-p-px0* dst)    (aref *tdc-p-px0* src)
        (aref *tdc-p-py0* dst)    (aref *tdc-p-py0* src)
        (aref *tdc-p-px1* dst)    (aref *tdc-p-px1* src)
        (aref *tdc-p-py1* dst)    (aref *tdc-p-py1* src)
        (aref *tdc-p-srcw* dst)   (aref *tdc-p-srcw* src)
        (aref *tdc-p-srch* dst)   (aref *tdc-p-srch* src)
        (aref *tdc-p-hinit* dst)  (aref *tdc-p-hinit* src)
        (aref *tdc-p-vinit* dst)  (aref *tdc-p-vinit* src)
        (aref *tdc-p-hinc* dst)   (aref *tdc-p-hinc* src)
        (aref *tdc-p-vinc* dst)   (aref *tdc-p-vinc* src)
        (aref *tdc-p-stride* dst) (aref *tdc-p-stride* src)
        (aref *tdc-p-hoff* dst)   (aref *tdc-p-hoff* src)
        (aref *tdc-p-voff* dst)   (aref *tdc-p-voff* src)
        (aref *tdc-p-flags* dst)  (aref *tdc-p-flags* src)
        (aref *tdc-p-bh* dst)     (aref *tdc-p-bh* src)
        (aref *tdc-p-bmode* dst)  (aref *tdc-p-bmode* src)
        (aref *tdc-p-k1* dst)     (aref *tdc-p-k1* src)
        (aref *tdc-p-k2* dst)     (aref *tdc-p-k2* src)
        (aref *tdc-p-sel* dst)    (aref *tdc-p-sel* src)
        (aref *tdc-p-depth* dst)  (aref *tdc-p-depth* src)
        (aref *tdc-p-wid* dst)    (aref *tdc-p-wid* src))
  nil)

(defun tdc-plan-swap (a b)
  "swap resolved window slots A and B"
  (declare (type u32 a b))
  (let ((addr (aref *tdc-p-addr* a)) (fmt (aref *tdc-p-fmt* a)) (bpp (aref *tdc-p-bpp* a))
        (px0 (aref *tdc-p-px0* a)) (py0 (aref *tdc-p-py0* a))
        (px1 (aref *tdc-p-px1* a)) (py1 (aref *tdc-p-py1* a))
        (srcw (aref *tdc-p-srcw* a)) (srch (aref *tdc-p-srch* a))
        (hinit (aref *tdc-p-hinit* a)) (vinit (aref *tdc-p-vinit* a))
        (hinc (aref *tdc-p-hinc* a)) (vinc (aref *tdc-p-vinc* a))
        (stride (aref *tdc-p-stride* a)) (hoff (aref *tdc-p-hoff* a)) (voff (aref *tdc-p-voff* a))
        (flags (aref *tdc-p-flags* a)) (bh (aref *tdc-p-bh* a)) (bmode (aref *tdc-p-bmode* a))
        (k1 (aref *tdc-p-k1* a)) (k2 (aref *tdc-p-k2* a)) (sel (aref *tdc-p-sel* a))
        (depth (aref *tdc-p-depth* a)) (wid (aref *tdc-p-wid* a)))
    (declare (type u64 addr)
             (type u32 fmt bpp px0 py0 px1 py1 srcw srch hinit vinit hinc vinc
                   stride hoff voff flags bh bmode k1 k2 sel depth wid))
    (tdc-plan-copy-slot a b)
    (setf (aref *tdc-p-addr* b) addr (aref *tdc-p-fmt* b) fmt (aref *tdc-p-bpp* b) bpp
          (aref *tdc-p-px0* b) px0 (aref *tdc-p-py0* b) py0 (aref *tdc-p-px1* b) px1 (aref *tdc-p-py1* b) py1
          (aref *tdc-p-srcw* b) srcw (aref *tdc-p-srch* b) srch
          (aref *tdc-p-hinit* b) hinit (aref *tdc-p-vinit* b) vinit
          (aref *tdc-p-hinc* b) hinc (aref *tdc-p-vinc* b) vinc
          (aref *tdc-p-stride* b) stride (aref *tdc-p-hoff* b) hoff (aref *tdc-p-voff* b) voff
          (aref *tdc-p-flags* b) flags (aref *tdc-p-bh* b) bh (aref *tdc-p-bmode* b) bmode
          (aref *tdc-p-k1* b) k1 (aref *tdc-p-k2* b) k2 (aref *tdc-p-sel* b) sel
          (aref *tdc-p-depth* b) depth (aref *tdc-p-wid* b) wid))
  nil)

(defun tdc-blend-noop-p (bypass-p fsc fdc fsa fda k1)
  "true when the window leaves destination colour and alpha untouched for every pixel"
  (declare (type u32 fsc fdc fsa fda k1))
  (and (not bypass-p)
       (= fsa +dc-fsa-zero+)
       (= fda +dc-fda-one+)
       (or (and (= fsc +dc-fsc-zero+) (= fdc +dc-fdc-one+))
           (and (= k1 0)
                (or (= fsc +dc-fsc-k1+) (= fsc +dc-fsc-k1-src+) (= fsc +dc-fsc-k1-dst+))
                (or (= fdc +dc-fdc-one+) (= fdc +dc-fdc-neg-k1+)
                    (= fdc +dc-fdc-neg-k1-src+) (= fdc +dc-fdc-neg-k1-dst+))))))

(defun tdc-classify-blend (fmt ctrl match nomatch)
  "classify T210 window blend registers (716h-718h) -> +DC-BMODE-*+; when all three are 0 (reset state),
   treat as opaque bypass so unblended setups work without programming 716h"
  (declare (type u32 fmt ctrl match nomatch))
  (let* ((bypass-p (or (logbitp +dc-blend-bypass-bit+ ctrl)
                       (and (= ctrl 0) (= match 0) (= nomatch 0))))
         (k1 (ldb (byte 8 8) ctrl))
         (k2 (ldb (byte 8 16) ctrl))
         ;; With COLOR_KEY_NONE (bits 26:25 = 0), hardware selects NOMATCH_SELECT (718h);
         ;; COLOR_KEY_SRC/DST are not modelled and fall back to NOMATCH_SELECT too.
         (fsc (ldb (byte 4 0) nomatch))
         (fdc (ldb (byte 4 4) nomatch))
         (fsa (ldb (byte 4 8) nomatch))
         (fda (ldb (byte 4 12) nomatch))
         (src-alpha-pass (and (= fda +dc-fda-zero+)
                              (or (and (= fsa +dc-fsa-k2+) (= k2 255))
                                  (and (= fsa +dc-fsa-k1+) (= k1 255))))))
    (declare (type u32 k1 k2 fsc fdc fsa fda))
    (cond (bypass-p +dc-bmode-opaque+)
          ((and src-alpha-pass (= fdc +dc-fdc-zero+)
                (or (= fsc +dc-fsc-one+) (and (= fsc +dc-fsc-k1+) (= k1 255))))
           +dc-bmode-opaque+)
          ((and src-alpha-pass (= fmt +fb-rgb565+) (= k1 255)
                (= fsc +dc-fsc-k1-src+) (= fdc +dc-fdc-neg-k1-src+))
           +dc-bmode-opaque+)
          ((and src-alpha-pass (= k1 255) (= fsc +dc-fsc-k1-src+) (= fdc +dc-fdc-neg-k1-src+))
           +dc-bmode-src-over+)
          ((and src-alpha-pass (= k1 255) (= fdc +dc-fdc-neg-k1-src+)
                (or (= fsc +dc-fsc-one+) (= fsc +dc-fsc-k1+)))
           +dc-bmode-premult+)
          (t +dc-bmode-general+))))

(defun tdc-prepare (d)
  "resolve all enabled visible active windows of D once for this frame into run-only plan arrays, sorted
   back-to-front by WINDOW_LAYER_DEPTH with full-panel opaque occlusion culling -> number of contributing windows"
  (declare (type tegra-dc d))
  (setq *tdc-p-n* 0 *tdc-p-opaque-base* 0 *tdc-p-fast-lin* 0
        *tdc-p-bg* (tdc-r d +dc-reg-bg-color+))
  (when (not (fb-shown-p d))
    (return-from tdc-prepare 0))
  (let ((pw (fb-width d))
        (ph (fb-height d))
        (n 0))
    (declare (type u32 pw ph n))
    (dotimes (w +dc-max-wins+)
      (let ((opts (tdc-active d w +dc-win-options+)))
        (declare (type u32 opts))
        (when (logbitp +dc-opt-enable+ opts)
          (let* ((fmt (tdc-depth-format (ldb (byte 7 0) (tdc-active d w +dc-win-color-depth+))))
                 (kind-reg (tdc-active d w +dc-winbuf-kind+))
                 (kind (logand kind-reg 3))
                 (pos (tdc-active d w +dc-win-position+))
                 (size (tdc-active d w +dc-win-size+))
                 (px0 (ldb (byte 13 0) pos))
                 (py0 (ldb (byte 13 16) pos))
                 (ww (ldb (byte 13 0) size))
                 (wh (ldb (byte 13 16) size)))
            (declare (type u32 fmt kind-reg kind pos size px0 py0 ww wh))
            (when (and (/= fmt 0) (or (= kind +dc-kind-pitch+) (= kind +dc-kind-block+))
                       (> ww 0) (> wh 0) (< px0 pw) (< py0 ph))
              (let* ((ctrl (tdc-active d w +dc-win-blend-ctrl+))
                     (match (tdc-active d w +dc-win-blend-match+))
                     (nomatch (tdc-active d w +dc-win-blend-nomatch+))
                     (bypass-p (or (logbitp +dc-blend-bypass-bit+ ctrl)
                                   (and (= ctrl 0) (= match 0) (= nomatch 0))))
                     (k1 (ldb (byte 8 8) ctrl))
                     (fsc (ldb (byte 4 0) nomatch))
                     (fdc (ldb (byte 4 4) nomatch))
                     (fsa (ldb (byte 4 8) nomatch))
                     (fda (ldb (byte 4 12) nomatch)))
                (declare (type u32 ctrl match nomatch k1 fsc fdc fsa fda))
                (unless (tdc-blend-noop-p bypass-p fsc fdc fsa fda k1)
                  (let* ((bpp (fb-bpp fmt))
                         (pre (tdc-active d w +dc-win-prescaled+))
                         (pre-hb (ldb (byte 15 0) pre))
                         (pre-v (ldb (byte 13 16) pre))
                         (src-w (if (> pre-hb 0) (max 1 (floor pre-hb bpp)) ww))
                         (src-h (if (> pre-v 0) pre-v wh))
                         (h-init (ldb (byte 16 0) (tdc-active d w +dc-win-h-init-dda+)))
                         (v-init (ldb (byte 16 0) (tdc-active d w +dc-win-v-init-dda+)))
                         (dda (tdc-active d w +dc-win-dda-inc+))
                         (h-inc-raw (ldb (byte 16 0) dda))
                         (v-inc-raw (ldb (byte 16 16) dda))
                         ;; Leave unprogrammed scaling registers (both prescaled and DDA_INC = 0) at 1:1.
                         (h-inc (if (and (= pre-hb 0) (= h-inc-raw 0)) +dc-dda-one+ h-inc-raw))
                         (v-inc (if (and (= pre-v 0) (= v-inc-raw 0)) +dc-dda-one+ v-inc-raw))
                         (h-dir (if (logbitp +dc-opt-h-dir+ opts) 1 0))
                         (v-dir (if (logbitp +dc-opt-v-dir+ opts) 1 0))
                         (scan-col (if (logbitp +dc-opt-scan-col+ opts) 1 0))
                         (block-p (if (= kind +dc-kind-block+) 1 0))
                         (unscaled-p (if (and (= h-init 0) (= v-init 0)
                                              (= h-inc +dc-dda-one+) (= v-inc +dc-dda-one+)
                                              (>= src-w ww) (>= src-h wh))
                                         1 0))
                         (flags (logior (if (= h-dir 1) +dc-pf-h-dir+ 0)
                                        (if (= v-dir 1) +dc-pf-v-dir+ 0)
                                        (if (= scan-col 1) +dc-pf-scan-col+ 0)
                                        (if (= block-p 1) +dc-pf-block+ 0)
                                        (if (= unscaled-p 1) +dc-pf-unscaled+ 0)))
                         (bh (min +dc-block-height-max+ (ldb (byte 3 4) kind-reg)))
                         (h-off-raw (tdc-active d w +dc-winbuf-h-off+))
                         ;; With H_DIRECTION=1, both (w-1)*bpp ([LINUXDC] dc.c) and w*bpp-1 (*unverified*: seen from firmware)
                         ;; align down to the first byte of the rightmost pixel.
                         (h-off (if (= h-dir 1) (logand h-off-raw (lognot (- bpp 1))) h-off-raw))
                         (v-off (tdc-active d w +dc-winbuf-v-off+)))
                    (declare (type u32 bpp pre pre-hb pre-v src-w src-h h-init v-init dda
                                   h-inc-raw v-inc-raw h-inc v-inc h-dir v-dir scan-col block-p
                                   unscaled-p flags bh h-off-raw h-off v-off))
                    (setf (aref *tdc-p-addr* n)   (tdc-win-addr d w)
                          (aref *tdc-p-fmt* n)    fmt
                          (aref *tdc-p-bpp* n)    bpp
                          (aref *tdc-p-px0* n)    px0
                          (aref *tdc-p-py0* n)    py0
                          (aref *tdc-p-px1* n)    (+ px0 ww)
                          (aref *tdc-p-py1* n)    (+ py0 wh)
                          (aref *tdc-p-srcw* n)   (- src-w 1)
                          (aref *tdc-p-srch* n)   (- src-h 1)
                          (aref *tdc-p-hinit* n)  (+ h-init +dc-dda-half+)
                          (aref *tdc-p-vinit* n)  (+ v-init +dc-dda-half+)
                          (aref *tdc-p-hinc* n)   h-inc
                          (aref *tdc-p-vinc* n)   v-inc
                          (aref *tdc-p-stride* n) (ldb (byte 16 0) (tdc-active d w +dc-win-line-stride+))
                          (aref *tdc-p-hoff* n)   h-off
                          (aref *tdc-p-voff* n)   v-off
                          (aref *tdc-p-flags* n)  flags
                          (aref *tdc-p-bh* n)     bh
                          (aref *tdc-p-bmode* n)  (tdc-classify-blend fmt ctrl match nomatch)
                          (aref *tdc-p-k1* n)     k1
                          (aref *tdc-p-k2* n)     (ldb (byte 8 16) ctrl)
                          (aref *tdc-p-sel* n)    nomatch
                          (aref *tdc-p-depth* n)  (ldb (byte 8 0) ctrl)
                          (aref *tdc-p-wid* n)    w)
                    (setq n (+ n 1))))))))))
    ;; Sort back-to-front: larger WINDOW_LAYER_DEPTH first (behind); equal depths put higher window index behind
    ;; so lower window index (A > B > C > D) stays on top (*unverified against T210 TRM*).
    (dotimes (i n)
      (let ((j (+ i 1)))
        (declare (type u32 j))
        (loop while (< j n) do
          (let ((di (aref *tdc-p-depth* i)) (dj (aref *tdc-p-depth* j))
                (wi (aref *tdc-p-wid* i))   (wj (aref *tdc-p-wid* j)))
            (declare (type u32 di dj wi wj))
            (when (or (< di dj) (and (= di dj) (< wi wj)))
              (tdc-plan-swap i j)))
          (setq j (+ j 1)))))
    ;; Drop any windows completely hidden behind a full-panel opaque window.
    (let ((base-idx 0) (k n))
      (declare (type u32 base-idx k))
      (loop while (> k 0) do
        (setq k (- k 1))
        (when (and (= (aref *tdc-p-bmode* k) +dc-bmode-opaque+)
                   (= (aref *tdc-p-px0* k) 0) (= (aref *tdc-p-py0* k) 0)
                   (>= (aref *tdc-p-px1* k) pw) (>= (aref *tdc-p-py1* k) ph))
          (setq base-idx k *tdc-p-opaque-base* 1)
          (return)))
      (when (> base-idx 0)
        (let ((m (- n base-idx)))
          (declare (type u32 m))
          (dotimes (i m) (tdc-plan-copy-slot i (+ base-idx i)))
          (setq n m))))
    (setq *tdc-p-n* n)
    ;; Single full-panel opaque unscaled forward pitch-linear window fast path.
    (when (and (= n 1) (= *tdc-p-opaque-base* 1) (= (aref *tdc-p-flags* 0) +dc-pf-unscaled+))
      (let ((st (aref *tdc-p-stride* 0)))
        (declare (type u32 st))
        (setq *tdc-p-fast-lin* 1
              *tdc-p-lin-base* (wrap 64 (+ (aref *tdc-p-addr* 0)
                                           (the u64 (aref *tdc-p-hoff* 0))
                                           (* (the u64 (aref *tdc-p-voff* 0)) st)))
              *tdc-p-lin-fmt* (aref *tdc-p-fmt* 0)
              *tdc-p-lin-bpp* (aref *tdc-p-bpp* 0)
              *tdc-p-lin-stride* st)))
    n))

(declaim (inline tdc-mul255 tdc-win-hits-p))

(defun tdc-mul255 (a b)
  "rounded (A * B) / 255 for 8-bit unsigned A and B"
  (declare (type u32 a b))
  (let ((x (+ (* a b) 128)))
    (declare (type u32 x))
    (ash (+ x (ash x -8)) -8)))

(defun tdc-win-hits-p (slot px py)
  "true when resolved window SLOT covers panel pixel (PX, PY)"
  (declare (type u32 slot px py))
  (and (>= px (aref *tdc-p-px0* slot)) (< px (aref *tdc-p-px1* slot))
       (>= py (aref *tdc-p-py0* slot)) (< py (aref *tdc-p-py1* slot))))

(defun tdc-win-sample (m slot px py)
  "fetch pixel of resolved window SLOT at panel pixel (PX, PY) through MC M's SMMU -> #xAABBGGRR.
   Storeless so DEFINE-PAGED on TMC-TRANSLATE caches every 4 KiB page across the frame loop."
  (declare (type tegra-mc m) (type u32 slot px py))
  (let* ((dx (wrap 32 (- px (aref *tdc-p-px0* slot))))
         (dy (wrap 32 (- py (aref *tdc-p-py0* slot))))
         (flags (aref *tdc-p-flags* slot))
         (bpp (aref *tdc-p-bpp* slot))
         ;; Nearest-neighbour sample from the 4.12 DDA accumulator (H/V_FILTER_P taps not applied).
         (uh (if (/= (logand flags +dc-pf-unscaled+) 0)
                 dx
                 (min (aref *tdc-p-srcw* slot)
                      (ash (wrap 32 (+ (aref *tdc-p-hinit* slot)
                                       (wrap 32 (* dx (aref *tdc-p-hinc* slot)))))
                           (- +dc-dda-shift+)))))
         (uv (if (/= (logand flags +dc-pf-unscaled+) 0)
                 dy
                 (min (aref *tdc-p-srch* slot)
                      (ash (wrap 32 (+ (aref *tdc-p-vinit* slot)
                                       (wrap 32 (* dy (aref *tdc-p-vinc* slot)))))
                           (- +dc-dda-shift+)))))
         ;; SCAN_COLUMN transposes panel (uh, uv) onto buffer (hx=uv, vy=uh); H/V_DIRECTION apply in buffer space.
         (hx (if (/= (logand flags +dc-pf-scan-col+) 0) uv uh))
         (vy (if (/= (logand flags +dc-pf-scan-col+) 0) uh uv))
         (hstep (wrap 32 (* hx bpp)))
         (hoff (aref *tdc-p-hoff* slot))
         (voff (aref *tdc-p-voff* slot))
         (mx (if (/= (logand flags +dc-pf-h-dir+) 0)
                 (if (>= hoff hstep) (wrap 32 (- hoff hstep)) 0)
                 (wrap 32 (+ hoff hstep))))
         (my (if (/= (logand flags +dc-pf-v-dir+) 0)
                 (if (>= voff vy) (wrap 32 (- voff vy)) 0)
                 (wrap 32 (+ voff vy))))
         (st (aref *tdc-p-stride* slot))
         (off (if (/= (logand flags +dc-pf-block+) 0)
                  (lib.surface:gob-offset-2d mx my st (aref *tdc-p-bh* slot) 0)
                  (wrap 64 (+ (* (the u64 my) st) (the u64 mx)))))
         (va (wrap 64 (+ (aref *tdc-p-addr* slot) off))))
    (declare (type u32 dx dy flags bpp uh uv hx vy hstep hoff voff mx my st)
             (type u64 off va))
    (fb-rgba (aref *tdc-p-fmt* slot) (tmc-translate m +dc-asid-reg+ va))))

(defun tdc-blend-general (slot src dst)
  "blend SRC over DST using resolved window SLOT's 4 T210 blend factors (DC_WIN_BLEND_NOMATCH_SELECT, [LINUXDC] dc.h)"
  (declare (type u32 slot src dst))
  (let* ((sel (aref *tdc-p-sel* slot))
         (k1 (aref *tdc-p-k1* slot))
         (k2 (aref *tdc-p-k2* slot))
         (sr (ldb (byte 8 0) src))  (sg (ldb (byte 8 8) src))
         (sb (ldb (byte 8 16) src)) (sa (ldb (byte 8 24) src))
         (dr (ldb (byte 8 0) dst))  (dg (ldb (byte 8 8) dst))
         (db (ldb (byte 8 16) dst)) (da (ldb (byte 8 24) dst))
         (fsc (case (ldb (byte 4 0) sel)
                (0 0) (1 255) (2 k1)
                (3 (tdc-mul255 k1 da))
                (4 (- 255 (tdc-mul255 k1 da)))
                (5 (tdc-mul255 k1 sa))
                (otherwise 255)))
         (fdc (case (ldb (byte 4 4) sel)
                (0 0) (1 255) (2 k1) (3 k2)
                (4 (tdc-mul255 k1 da))
                (5 (- 255 (tdc-mul255 k1 da)))
                (6 (- 255 (tdc-mul255 k1 sa)))
                (7 (- 255 k1))
                (otherwise 0)))
         (fsa (case (ldb (byte 4 8) sel)
                (0 0) (1 k1) (2 k2)
                (3 (- 255 (tdc-mul255 k1 da)))
                (otherwise 255)))
         (fda (case (ldb (byte 4 12) sel)
                (0 0) (1 255)
                (2 (- 255 (tdc-mul255 k1 sa)))
                (3 k2)
                (otherwise 0)))
         (or-c (min 255 (+ (tdc-mul255 sr fsc) (tdc-mul255 dr fdc))))
         (og-c (min 255 (+ (tdc-mul255 sg fsc) (tdc-mul255 dg fdc))))
         (ob-c (min 255 (+ (tdc-mul255 sb fsc) (tdc-mul255 db fdc))))
         (oa-c (min 255 (+ (tdc-mul255 sa fsa) (tdc-mul255 da fda)))))
    (declare (type u32 sel k1 k2 sr sg sb sa dr dg db da fsc fdc fsa fda or-c og-c ob-c oa-c))
    (logior or-c (ash og-c 8) (ash ob-c 16) (ash oa-c 24))))

(defun tdc-blend-slot (slot src dst)
  "blend window SLOT's pixel SRC over accumulated pixel DST -> #xAABBGGRR"
  (declare (type u32 slot src dst))
  (let ((mode (aref *tdc-p-bmode* slot)))
    (declare (type u32 mode))
    (cond ((= mode +dc-bmode-opaque+) src)
          ((= mode +dc-bmode-src-over+)
           (let ((sa (ldb (byte 8 24) src)))
             (declare (type u32 sa))
             (cond ((= sa 255) src)
                   ((= sa 0) (logand dst #x00FFFFFF))
                   (t (let ((inv (- 255 sa)))
                        (declare (type u32 inv))
                        (logior (min 255 (+ (tdc-mul255 (ldb (byte 8 0) src) sa) (tdc-mul255 (ldb (byte 8 0) dst) inv)))
                                (ash (min 255 (+ (tdc-mul255 (ldb (byte 8 8) src) sa) (tdc-mul255 (ldb (byte 8 8) dst) inv))) 8)
                                (ash (min 255 (+ (tdc-mul255 (ldb (byte 8 16) src) sa) (tdc-mul255 (ldb (byte 8 16) dst) inv))) 16)
                                (ash sa 24)))))))
          ((= mode +dc-bmode-premult+)
           (let ((sa (ldb (byte 8 24) src)))
             (declare (type u32 sa))
             (if (= sa 255)
                 src
                 (let ((inv (- 255 sa)))
                   (declare (type u32 inv))
                   (logior (min 255 (+ (ldb (byte 8 0) src) (tdc-mul255 (ldb (byte 8 0) dst) inv)))
                           (ash (min 255 (+ (ldb (byte 8 8) src) (tdc-mul255 (ldb (byte 8 8) dst) inv))) 8)
                           (ash (min 255 (+ (ldb (byte 8 16) src) (tdc-mul255 (ldb (byte 8 16) dst) inv))) 16)
                           (ash sa 24))))))
          (t (tdc-blend-general slot src dst)))))

(defun tdc-compose-range (m count px py)
  "compose windows 0 below COUNT back-to-front at panel pixel (PX, PY) -> #xAABBGGRR"
  (declare (type tegra-mc m) (type u32 count px py))
  (let ((acc (if (and (> count 0) (= *tdc-p-opaque-base* 1))
                 (tdc-win-sample m 0 px py)
                 *tdc-p-bg*))
        (start (if (and (> count 0) (= *tdc-p-opaque-base* 1)) 1 0)))
    (declare (type u32 acc start))
    (loop while (< start count) do
      (when (tdc-win-hits-p start px py)
        (setq acc (tdc-blend-slot start (tdc-win-sample m start px py) acc)))
      (setq start (+ start 1)))
    acc))

(defun tdc-pixel (d m px py)
  "composed panel pixel at (PX, PY) after TDC-PREPARE -> #xAABBGGRR; storeless so DEFINE-PAGED stays active"
  (declare (type tegra-dc d) (type tegra-mc m) (type u32 px py) (ignorable d))
  (cond ((= *tdc-p-fast-lin* 1)
         (fb-rgba *tdc-p-lin-fmt*
                  (tmc-translate m +dc-asid-reg+
                                 (wrap 64 (+ *tdc-p-lin-base*
                                             (* (the u64 py) *tdc-p-lin-stride*)
                                             (* (the u64 px) *tdc-p-lin-bpp*))))))
        ((= *tdc-p-n* 0) *tdc-p-bg*)
        ((and (= *tdc-p-n* 1) (= *tdc-p-opaque-base* 1))
         (tdc-win-sample m 0 px py))
        (t
         ;; Short-circuit when the topmost window covers (PX, PY) and its pixel is opaque,
         ;; avoiding fetches from occluded lower windows (such as a 2x2 underlay behind a full panel).
         (let* ((top (- *tdc-p-n* 1))
                (tmode (aref *tdc-p-bmode* top)))
           (declare (type u32 top tmode))
           (if (and (< tmode +dc-bmode-general+) (tdc-win-hits-p top px py))
               (let ((src (tdc-win-sample m top px py)))
                 (declare (type u32 src))
                 (if (or (= tmode +dc-bmode-opaque+) (= (ash src -24) 255))
                     src
                     (tdc-blend-slot top src (tdc-compose-range m top px py))))
               (tdc-compose-range m *tdc-p-n* px py))))))

(defun tdc-compose-pixel (d m px py)
  "prepare D and return the composed panel pixel at (PX, PY) -> #xAABBGGRR"
  (declare (type tegra-dc d) (type tegra-mc m) (type u32 px py))
  (tdc-prepare d)
  (tdc-pixel d m px py))

(defun tdc-fetch (d m off)
  "the pixel at byte OFF of the primary FB surface, as the DC fetches it: the device address through the SMMU of M
   (the DC's client), the pixel as A:B:G:R"
  (declare (type tegra-dc d) (type tegra-mc m) (type u64 off))
  (fb-rgba (fb-format d) (tmc-translate m +dc-asid-reg+ (wrap 64 (+ (fb-addr d) off)))))

(defun tdc-hash (d m)
  "32-bit FNV-1a hash of the composed panel picture (TDC-PIXEL over FB-WIDTH x FB-HEIGHT); 0 when nothing is shown"
  (declare (type tegra-dc d) (type tegra-mc m))
  (if (not (fb-shown-p d))
      0
      (progn
        (tdc-prepare d)
        (let ((h #x811C9DC5) (w (fb-width d)) (ht (fb-height d)))
          (declare (type u32 h w ht))
          (dotimes (y ht)
            (dotimes (x w)
              (setq h (fb-hash-pixel h (tdc-pixel d m x y)))))
          h))))
