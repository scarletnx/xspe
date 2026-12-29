;;;; cafehw.lisp - the Wii U's side of Cafe OS (src/os/cafe): its hooks on Espresso and Latte.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defun cafe-hw-read8 (ea)
  (declare (type u32 ea))
  (wiiu-read8 (ppc-translate-or-ea (cur-cpu) ea 0)))

(defun cafe-hw-write8 (ea v)
  (declare (type u32 ea) (type u8 v))
  (wiiu-write8 (ppc-translate-or-ea (cur-cpu) ea 0) v)
  nil)

(defun cafe-hw-read32 (ea)
  (declare (type u32 ea))
  (wiiu-read32 (ppc-translate-or-ea (cur-cpu) ea 0)))

(defun cafe-hw-write32 (ea v)
  (declare (type u32 ea v))
  (wiiu-write32 (ppc-translate-or-ea (cur-cpu) ea 0) v)
  nil)

(defun cafe-hw-backing (addr)
  (declare (type u32 addr))
  (ram-backing-addr addr))

(defun cafe-hw-flat-ram-p (a0 a1)
  "1 when MSR[DR]=0 and backing RAM range [A0, A1] lies inside one flat non-code region (MEM0, MEM2, or overlay)."
  (declare (type u32 a0 a1))
  (if (and (= (logand (ppu-msr (cur-cpu)) #x10) 0)
           (<= a0 a1)
           (or (and (>= a0 +mem2-base+) (< a1 (+ +mem2-base+ +mem2-size+)))
               (and (>= a0 +mem0-base+) (< a1 (+ +mem0-base+ +mem0-size+)))
               (and (>= a0 +overlay-ram+) (< a1 (+ +overlay-ram+ +overlay-size+)))))
      1 0))

(defun cafe-hw-mem-base (kind)
  "Base guest address of memory arena KIND (1: MEM1, 2: MEM2, 8: MEM0/FG, 9: Overlay)."
  (declare (type u32 kind))
  (case kind
    (1 +mem1-base+)
    (2 +mem2-base+)
    (8 +mem0-base+)
    (9 +overlay-base+)
    (otherwise 0)))

(defun cafe-hw-mem-size (kind)
  "Size in bytes of memory arena KIND (1: MEM1, 2: MEM2, 8: MEM0/FG, 9: Overlay)."
  (declare (type u32 kind))
  (case kind
    (1 +mem1-size+)
    (2 +mem2-size+)
    (8 +mem0-size+)
    (9 +overlay-size+)
    (otherwise 0)))

(defun cafe-hw-exit (code)
  (declare (type u32 code))
  (setq *exit-code* code *wiiu-stop* 2)
  nil)

(defun cafe-hw-fb (disp)
  (declare (type u32 disp))
  (if (= disp 0) *tv-fb-addr* *drc-fb-addr*))

(defun cafe-hw-fb-width (disp)
  (declare (type u32 disp))
  (if (= disp 0) *tv-fb-w* *drc-fb-w*))

(defun cafe-hw-fb-height (disp)
  (declare (type u32 disp))
  (if (= disp 0) *tv-fb-h* *drc-fb-h*))

(defun cafe-hw-fb-stride (disp)
  (declare (type u32 disp))
  (if (= disp 0) *tv-fb-stride* *drc-fb-stride*))

(defun cafe-hw-set-fb (disp addr)
  (declare (type u32 disp addr))
  (if (= disp 0) (setq *tv-fb-addr* addr) (setq *drc-fb-addr* addr))
  nil)

(defun cafe-hw-set-screen-buffer (disp addr)
  (declare (type u32 disp addr))
  (if (= disp 0)
      (setq *tv-fb-addr* addr *tv-fb-fmt* +tv-fmt-rgba8888+)
      (setq *drc-fb-addr* addr))
  nil)

(defun cafe-hw-set-tv-size (w h)
  (declare (type u32 w h))
  (setq *tv-fb-w* w *tv-fb-h* h *tv-fb-stride* w)
  nil)

(defun cafe-hw-set-tv-format (fmt)
  (declare (type u32 fmt))
  (setq *tv-fb-fmt* (if (= fmt 1) +tv-fmt-rgb565+ +tv-fmt-rgba8888+))
  nil)

(defun cafe-hw-set-enable (disp on)
  (declare (type u32 disp on))
  (if (= disp 0) (setq *tv-enabled* on) (setq *drc-enabled* on))
  nil)

(defun cafe-hw-flip ()
  (setq *gx2-swap-count* (+ *gx2-swap-count* 1)
        *gx2-flip-count* (+ *gx2-flip-count* 1)
        *frames* (+ *frames* 1)
        *frame-done* 1)
  (latte-raise-vsync)
  (wiiu-frame)
  nil)

(defun cafe-hw-vsync ()
  (latte-raise-vsync)
  nil)

(defun cafe-hw-swap-count () (wrap 32 *gx2-swap-count*))
(defun cafe-hw-flip-count () (wrap 32 *gx2-flip-count*))
(defun cafe-hw-vbl-count () *vbl-count*)
(defun cafe-hw-advance-tb (target-tb)
  (declare (type u64 target-tb))
  (let ((at (wrap 64 (* target-tb +tb-ratio+))))
    (declare (type u64 at))
    (when (> at *now*) (setq *now* at)))
  nil)
(defhid-pad wiiu-pad
  (a       :button :place (40 0)    :bit 15)
  (b       :button :place (30 10)   :bit 14)
  (x       :button :place (30 -10)  :bit 13)
  (y       :button :place (20 0)    :bit 12)
  (left    :button :place (-40 0)   :bit 11)
  (right   :button :place (-20 0)   :bit 10)
  (up      :button :place (-30 -10) :bit 9)
  (down    :button :place (-30 10)  :bit 8)
  (zl      :button :place (-30 -40) :bit 7)
  (zr      :button :place (30 -40)  :bit 6)
  (l       :button :place (-30 -30) :bit 5)
  (r       :button :place (30 -30)  :bit 4)
  (plus    :button :place (10 -5)   :bit 3  :role :start)
  (minus   :button :place (-10 -5)  :bit 2  :role :select)
  (stick-l :button :place (-15 20)  :bit 18 :role :press)
  (stick-r :button :place (15 20)   :bit 17 :role :press)
  (lx      :axis   :axis :x :place (-15 20) :form :s16)
  (ly      :axis   :axis :y :place (-15 20) :form :s16)
  (rx      :axis   :axis :x :place (15 20)  :form :s16)
  (ry      :axis   :axis :y :place (15 20)  :form :s16))

(defun cafe-hw-pad-hold ()
  (logior *vpad-hold* (hid-pad-buttons wiiu-pad (host-hid-sample 0) 0)))

(defun cafe-hw-pad-axis (idx)
  "Read GamePad analog stick axis IDX (0=LX, 1=LY, 2=RX, 3=RY) in [-32768, 32767] (+X right, +Y up)."
  (declare (type u32 idx))
  (let* ((s (host-hid-sample 0))
         (ov (case idx (0 *vpad-lx*) (1 *vpad-ly*) (2 *vpad-rx*) (3 *vpad-ry*) (otherwise 0))))
    (declare (type u64 s) (type s32 ov))
    (if (/= ov 0)
        ov
        (case idx
          (0 (hid-pad-axis wiiu-pad lx 0 s))
          (1 (let ((y (hid-pad-axis wiiu-pad ly 0 s)))
               (declare (type s32 y))
               (if (= y -32768) 32767 (- y))))
          (2 (hid-pad-axis wiiu-pad rx 0 s))
          (3 (let ((y (hid-pad-axis wiiu-pad ry 0 s)))
               (declare (type s32 y))
               (if (= y -32768) 32767 (- y))))
          (otherwise 0)))))
