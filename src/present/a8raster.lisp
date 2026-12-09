;;;; a8raster.lisp - the software rasterizer's assembled triangles drawn by the Adreno (XSPE_GPU=adreno): its surfaces mirrored in GPU memory, the machine's fragment programs as ir3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; swraster.lisp shades the vertices and assembles the triangles (clip space, 16 varyings a vertex); here, where the
;;;; draw is one the Adreno takes, those triangles go to src/isa/adreno/draw.lisp in place of the CPU's tiles
;;;; (PRESENT-SW-GPU-DRAW): the fragment program the pair compiles to ir3 (the hooks PRESENT-A8-FRAGMENT-HASH,
;;;; -COMPILE, -CONSTANTS and -VARYING: src/sys/ps3/presenta8.lisp for the RSX), the draw's state as the draw's ST
;;;; (depth test and writes, blending, viewport, scissor), its textures decoded by the CPU (SW-TEXEL: every format
;;;; the software path reads) into RGBA8 with their samplers (tex.lisp). The Adreno's rules are Vulkan's, as the
;;;; software rasterizer's.
;;;;
;;;; In place, where the GPU shares the CPU's memory: the machine names the guest memory its surfaces live in
;;;; (PRESENT-A8-GUEST-BASE, -SIZE: the PS3's RSX local memory) and which colour formats are 32-bit A R G B bytes
;;;; (PRESENT-A8-GUEST-ARGB). A target in that memory, of such a format, is drawn where the guest has it: its pages
;;;; mapped for the GPU as it is first drawn (kmd-import-useraddr; a window of its own rows, as KGSL pins every page
;;;; it maps: never the machine's whole memory), up to 8 windows, all given back when a ninth is needed; no copy, the
;;;; CPU's floats loaded from and stored to guest memory instead of a copy's, its cache cleaned before the GPU's
;;;; draw and invalidated before the CPU reads. Where the kernel maps no user memory, or the machine names none, the
;;;; copies below; the way taken is said.
;;;;
;;;; Surfaces: each colour surface of the software path has a copy in GPU memory, RGBA8 (an 8-bit format only:
;;;; another is drawn by the CPU), and each depth surface a D32 buffer the GPU alone reads; a mark says where a
;;;; colour surface's truth is. A GPU draw uploads a target the CPU holds first; anything of the CPU's that reads a
;;;; surface (its tiles, a clear, a write-back, a flip, a pixel asked: PRESENT-SW-GPU-SYNC) downloads the ones the
;;;; GPU holds. A depth buffer the CPU cleared is cleared on the GPU before its next GPU draw (to the value of the
;;;; CPU's first pixel); a depth surface the CPU drew into after the GPU did is not carried (counted, said).
;;;;
;;;; Not taken (the CPU draws them, each reason counted and said in the pair's summary): points and lines, more than
;;;; one colour target, a target format other than 8 bits a channel, stencil, the alpha test, logic operations, a
;;;; colour write mask, a blend factor or operation the Adreno has no form of (constants, the RSX's signed ones),
;;;; a texture other than 2D or with unnormalized coordinates, a fragment program the pair or grvadreno refuses.
;;;; Every draw is submitted and waited for (one second at most); a failure turns the GPU path off for the run,
;;;; said with its step.

(in-package :present)

(defconstant +a8r-cmd-bytes+ 1048576)
(defconstant +a8r-prog-bytes+ 4194304 "the programs' store: VS at 0, fragment programs after it")
(defconstant +a8r-vtx-bytes+ 16777216)
(defconstant +a8r-desc-bytes+ 4096 "16 slots: textures 0 .. 7, samplers 8 .. 15")
(defconstant +a8r-surf-bytes+ 67108864 "the colour surfaces' copies, RGBA8")
(defconstant +a8r-depth-bytes+ 33554432 "the depth buffers, D32")
(defconstant +a8r-tex-bytes+ 33554432 "the draw's textures, RGBA8")
(defconstant +a8r-nvary-max+ 15)
(defconstant +a8r-programs+ 256)

(declaim (type u32 *a8r-state* *a8r-said* *a8r-inplace* *a8r-gbase* *a8r-gsize* *a8r-win-first* *a8r-nwin*
               *a8r-wins-made*))
(defparameter *a8r-inplace* 0 "1: the machine's surfaces drawn where they are, in guest memory")
(defparameter *a8r-gbase* 0)
(defparameter *a8r-gsize* 0)
(defparameter *a8r-win-first* 0 "the device's buffer number of the first window of guest memory")
(defparameter *a8r-nwin* 0 "windows mapped now")
(defparameter *a8r-wins-made* 0 "windows mapped since the device opened")
(defvar *a8r-win-ea* (make-array 8 :element-type 'u32 :initial-element 0) "a window's first guest byte")
(defvar *a8r-win-size* (make-array 8 :element-type 'u32 :initial-element 0) "its bytes")
(defvar *a8r-sf-inplace* (make-array 16 :element-type 'u8 :initial-element 0) "1: the GPU drew the surface in place")
(defvar *a8r-sf-win* (make-array 16 :element-type 'u8 :initial-element 0) "the window the surface was drawn through")
(declaim (type (simple-array u32 (8)) *a8r-win-ea* *a8r-win-size*)
         (type (simple-array u8 (16)) *a8r-sf-inplace* *a8r-sf-win*))
(defparameter *a8r-state* 0 "0 not opened, 1 on, 2 off for the run")
(defparameter *a8r-said* 0)
(defvar *a8r-k* (isa.adreno::make-kmd))
(declaim (type isa.adreno::kmd *a8r-k*))

;; the colour surfaces' copies and the depth buffers, by the software path's slot (16)
(defvar *a8r-sf-at* (make-array 16 :element-type 'u32 :initial-element 0) "byte offset in its bo")
(defvar *a8r-sf-size* (make-array 16 :element-type 'u32 :initial-element 0) "0: none made yet")
(defvar *a8r-sf-gpu* (make-array 16 :element-type 'u8 :initial-element 0) "1: the copy holds the truth")
(defvar *a8r-sf-zclear* (make-array 16 :element-type 'u8 :initial-element 0) "1: the CPU cleared it since")
(defvar *a8r-sf-zgpu* (make-array 16 :element-type 'u8 :initial-element 0) "1: the GPU drew depth into it")
(declaim (type (simple-array u32 (16)) *a8r-sf-at* *a8r-sf-size*) (type (simple-array u8 (16)) *a8r-sf-gpu* *a8r-sf-zclear* *a8r-sf-zgpu*))
(declaim (type u32 *a8r-surf-next* *a8r-depth-next*))
(defparameter *a8r-surf-next* 0)
(defparameter *a8r-depth-next* 0)

;; the fragment programs uploaded: hash, byte offset, instructions, registers, stack, whole quads, constants
(defvar *a8r-p-hash* (make-array 256 :element-type 'u64 :initial-element 0))
(defvar *a8r-p-at* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *a8r-p-n* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *a8r-p-regs* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *a8r-p-stack* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *a8r-p-quad* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *a8r-p-cbn* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *a8r-p-cb* (make-array 258048 :element-type 'u32 :initial-element 0) "program i's bank keys at 1008 i")
(declaim (type (simple-array u64 (256)) *a8r-p-hash*)
         (type (simple-array u32 (256)) *a8r-p-at* *a8r-p-n* *a8r-p-regs* *a8r-p-stack* *a8r-p-quad* *a8r-p-cbn*)
         (type (simple-array u32 (258048)) *a8r-p-cb*))
(declaim (type u32 *a8r-nprog* *a8r-prog-next* *a8r-vs-n*))
(defparameter *a8r-nprog* 0)
(defparameter *a8r-prog-next* 4096)
(defparameter *a8r-vs-n* 0)

(defvar *a8r-st* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *a8r-st-clear* (make-array 16 :element-type 'u32 :initial-element 0) "a depth clear's state")
(defvar *a8r-consts* (make-array 1024 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u32 (16)) *a8r-st* *a8r-st-clear*) (type (simple-array u32 (1024)) *a8r-consts*))

;; the reasons a draw is the CPU's, counted
(defconstant +a8r-r-off+ 0)
(defconstant +a8r-r-kind+ 1)
(defconstant +a8r-r-targets+ 2)
(defconstant +a8r-r-format+ 3)
(defconstant +a8r-r-state+ 4)
(defconstant +a8r-r-blend+ 5)
(defconstant +a8r-r-texture+ 6)
(defconstant +a8r-r-program+ 7)
(defconstant +a8r-r-room+ 8)
(defvar *a8r-why* (make-array 9 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u32 (9)) *a8r-why*) (type u32 *a8r-draws* *a8r-zlost*))
(defparameter *a8r-draws* 0 "draws the GPU drew")
(defparameter *a8r-zlost* 0 "depth surfaces the CPU drew into after the GPU")

;;; ---- the pair's hooks (src/sys/ps3/presenta8.lisp for the RSX): none by default, every draw the CPU's

(declaim (notinline present-a8-fragment-hash present-a8-fragment-compile present-a8-constants present-a8-varying))
(defun present-a8-fragment-hash (gfx)
  "the draw's fragment program's identity, or 0 when the pair has none to compile"
  (declare (type gfx gfx) (ignorable gfx))
  0)
(defun present-a8-fragment-compile (gfx)
  "the draw's fragment program as ir3 in isel::*ad-code* (grvadreno-compile-fs, *ad-inloc* the pair's) -> its
   instructions, or 0 refused"
  (declare (type gfx gfx) (ignorable gfx))
  0)
(defun present-a8-constants (gfx key)
  "the draw's constant bank word KEY names (bank << 16 | index)"
  (declare (type gfx gfx) (type u32 key) (ignorable gfx key))
  0)
(declaim (notinline present-a8-guest-base present-a8-guest-size present-a8-guest-argb))
(defun present-a8-guest-base () "the guest memory the machine's surfaces live in: its first byte" 0)
(defun present-a8-guest-size () "its size, 0 for none (the copies)" 0)
(defun present-a8-guest-argb (code)
  "1 when colour format CODE is 32-bit, its bytes A R G B in guest memory (drawn there in place)"
  (declare (type u32 code) (ignorable code))
  0)

(defun present-a8-varying (slot)
  "the software varying at the draw's varying SLOT (0 .. 14; 16 the vertex's clip w), or 255 past the last"
  (declare (type u32 slot) (ignorable slot))
  255)

;;; ---- the device

(defun a8r-off (what value)
  "the GPU path off for the run, said with its step"
  (declare (type string what) (type u32 value))
  (setq *a8r-state* 2)
  (host-write-string "present: the Adreno's draws are off for the run: ") (host-write-string what)
  (host-write-string " (") (host-write-udec value) (host-write-string "); the CPU draws") (host-newline)
  0)

(defun a8r-open ()
  "the GPU path's device and buffers -> 1, or 0 (off, said)"
  (let ((k *a8r-k*))
    (cond ((/= (isa.adreno::kmd-open-kgsl k) 1) (a8r-off "KGSL did not open" 0))
          ((/= (isa.adreno::kmd-check-chip k) 1) (a8r-off "the chip is not the build's model" 0))
          ((/= (isa.adreno::kmd-context k) 1) (a8r-off "no context" 0))
          ((not (and (= (isa.adreno::kmd-alloc k +a8r-cmd-bytes+) 0) (= (isa.adreno::kmd-alloc k +a8r-prog-bytes+) 1)
                     (= (isa.adreno::kmd-alloc k +a8r-vtx-bytes+) 2) (= (isa.adreno::kmd-alloc k +a8r-desc-bytes+) 3)
                     (= (isa.adreno::kmd-alloc k +a8r-surf-bytes+) 4) (= (isa.adreno::kmd-alloc k +a8r-depth-bytes+) 5)
                     (= (isa.adreno::kmd-alloc k +a8r-tex-bytes+) 6)))
           (a8r-off "a buffer was refused" 0))
          (t
           ;; the vertex program: its end alone (the vertices come shaded), padded to 16
           (let ((pm (aref (isa.adreno::kmd-map k) 1)) (w (isa.adreno:ir3-encode "end")))
             (declare (type u32 pm) (type u64 w))
             (dotimes (i 16)
               (isa.adreno::host-adreno-map-write32 pm (* 8 i) (if (= i 0) (ldb (byte 32 0) w) 0))
               (isa.adreno::host-adreno-map-write32 pm (+ (* 8 i) 4) (if (= i 0) (ldb (byte 32 32) w) 0))))
           (setq *a8r-vs-n* 16 *a8r-state* 1)
           ;; the machine's guest memory in place, each target's window mapped as it is drawn; else the copies
           (let ((base (present-a8-guest-base)) (size (present-a8-guest-size)))
             (declare (type u32 base size))
             (setq *a8r-win-first* (isa.adreno::kmd-nbos k) *a8r-nwin* 0)
             (if (= size 0)
                 (progn (host-write-string "present: the Adreno draws into copies: the machine names no guest memory")
                        (host-newline))
                 (progn (setq *a8r-inplace* 1 *a8r-gbase* base *a8r-gsize* size)
                        (host-write-string "present: the Adreno draws in place, in guest memory at ")
                        (host-write-hex base 8) (host-write-string " (") (host-write-udec (ash size -20))
                        (host-write-string " MiB), shared with the CPU: each target's rows mapped as it is drawn")
                        (host-newline))))
           1))))

(defun a8r-gpitch (slot)
  "colour surface SLOT's row bytes in guest memory"
  (declare (type u32 slot))
  (if (= (aref *sw-sf-pitch* slot) 0) (* 4 (aref *sw-sf-width* slot)) (aref *sw-sf-pitch* slot)))

(defun a8r-inplace-ok (slot)
  "1 when colour surface SLOT is drawn in place: mapped guest memory, A R G B bytes, rows the GPU's alignment"
  (declare (type u32 slot))
  (let ((ea (ldb (byte 32 0) (aref *sw-sf-address* slot))) (pitch (a8r-gpitch slot)))
    (declare (type u32 ea pitch))
    (if (and (= *a8r-inplace* 1) (= (present-a8-guest-argb (aref *sw-sf-format* slot)) 1)
             (= (logand pitch 63) 0) (= (logand ea 63) 0) (>= ea *a8r-gbase*)
             (<= (+ (- ea *a8r-gbase*) (* pitch (aref *sw-sf-height* slot))) *a8r-gsize*))
        1 0)))

(defun a8r-window (slot)
  "the window of guest memory colour surface SLOT is drawn through: one mapped already that holds its rows, else a
new one of its pages (every window given back first when 8 are mapped, the GPU's surfaces read back before); 8 when
the kernel maps none (the copies from then on, said)"
  (declare (type u32 slot))
  (let* ((ea (ldb (byte 32 0) (aref *sw-sf-address* slot)))
         (start (logand ea #xFFFFF000))
         (end (logand (+ ea (* (a8r-gpitch slot) (aref *sw-sf-height* slot)) 4095) #x1FFFFF000)))
    (declare (type u32 ea start) (type (unsigned-byte 33) end))
    (dotimes (i *a8r-nwin*)
      (when (and (<= (aref *a8r-win-ea* i) start) (<= end (+ (aref *a8r-win-ea* i) (aref *a8r-win-size* i))))
        (return-from a8r-window i)))
    (when (= *a8r-nwin* 8)
      (present-sw-gpu-sync)
      (when (= (isa.adreno::kmd-free-from *a8r-k* *a8r-win-first*) 0)
        (setq *a8r-inplace* 0)
        (host-write-string "present: the Adreno draws into copies from now: its windows of guest memory were not given back")
        (host-newline)
        (return-from a8r-window 8))
      (setq *a8r-nwin* 0))
    (let ((b (isa.adreno::kmd-import-useraddr *a8r-k* (isa.adreno::host-adreno-guest-addr start) (- end start))))
      (declare (type (signed-byte 32) b))
      (when (< b 0)
        (setq *a8r-inplace* 0)
        (host-write-string "present: the Adreno draws into copies from now: guest memory at ") (host-write-hex start 8)
        (host-write-string ", ") (host-write-udec (- end start)) (host-write-string " bytes, was not mapped in place")
        (host-newline)
        (return-from a8r-window 8))
      (setf (aref *a8r-win-ea* *a8r-nwin*) start (aref *a8r-win-size* *a8r-nwin*) (- end start))
      (incf *a8r-wins-made*)
      (incf *a8r-nwin*)
      (1- *a8r-nwin*))))

(defun a8r-target-iova (slot)
  "colour surface SLOT's first byte for the GPU, through its window"
  (declare (type u32 slot))
  (let ((w (aref *a8r-sf-win* slot)))
    (+ (aref (isa.adreno::kmd-iova *a8r-k*) (+ *a8r-win-first* w))
       (- (ldb (byte 32 0) (aref *sw-sf-address* slot)) (aref *a8r-win-ea* w)))))

(defun a8r-sync-guest (slot op)
  "colour surface SLOT's rows in guest memory through the CPU's caches (OP 1 clean, 2 invalidate), by its window"
  (declare (type u32 slot op))
  (let ((w (aref *a8r-sf-win* slot)))
    (isa.adreno::kmd-sync-cache *a8r-k* (+ *a8r-win-first* w)
                                (- (ldb (byte 32 0) (aref *sw-sf-address* slot)) (aref *a8r-win-ea* w))
                                (* (a8r-gpitch slot) (aref *sw-sf-height* slot)) op)))

(defun a8r-load-guest (slot)
  "colour surface SLOT's floats from its pixels in guest memory (A R G B bytes)"
  (declare (type u32 slot))
  (let ((ea (ldb (byte 32 0) (aref *sw-sf-address* slot))) (w (aref *sw-sf-width* slot)) (h (aref *sw-sf-height* slot))
        (base (aref *sw-sf-base* slot)) (pitch (a8r-gpitch slot)))
    (declare (type u32 ea w h base pitch))
    (dotimes (y h)
      (dotimes (x w)
        (let ((at (+ ea (* y pitch) (* 4 x))) (p (+ base (* 4 (+ (* y w) x)))))
          (declare (type u32 at p))
          (setf (aref *sw-color* p) (/ (float (mem-read 8 (+ at 1)) 1.0) 255.0)
                (aref *sw-color* (+ p 1)) (/ (float (mem-read 8 (+ at 2)) 1.0) 255.0)
                (aref *sw-color* (+ p 2)) (/ (float (mem-read 8 (+ at 3)) 1.0) 255.0)
                (aref *sw-color* (+ p 3)) (/ (float (mem-read 8 at) 1.0) 255.0)))))))

(defun a8r-store-guest (slot)
  "colour surface SLOT's floats into its pixels in guest memory (A R G B bytes)"
  (declare (type u32 slot))
  (let ((ea (ldb (byte 32 0) (aref *sw-sf-address* slot))) (w (aref *sw-sf-width* slot)) (h (aref *sw-sf-height* slot))
        (base (aref *sw-sf-base* slot)) (pitch (a8r-gpitch slot)))
    (declare (type u32 ea w h base pitch))
    (dotimes (y h)
      (dotimes (x w)
        (let ((at (+ ea (* y pitch) (* 4 x))) (p (+ base (* 4 (+ (* y w) x)))))
          (declare (type u32 at p))
          (mem-write 8 at (sw-unorm-int (aref *sw-color* (+ p 3)) 8))
          (mem-write 8 (+ at 1) (sw-unorm-int (aref *sw-color* p) 8))
          (mem-write 8 (+ at 2) (sw-unorm-int (aref *sw-color* (+ p 1)) 8))
          (mem-write 8 (+ at 3) (sw-unorm-int (aref *sw-color* (+ p 2)) 8)))))))

(defun a8r-submit (end)
  "the commands up to dword END run and waited for -> 1, or 0 (off, said)"
  (declare (type u32 end))
  (cond ((= end 0) (a8r-off "the draw's commands were refused" 0))
        ((/= (isa.adreno::kmd-submit *a8r-k* 0 end) 1) (a8r-off "the submit failed" end))
        ((/= (isa.adreno::kmd-wait *a8r-k* 1000) 1) (a8r-off "the draw did not end in a second" end))
        (t 1)))

;;; ---- surfaces

;; the guest colour formats an RGBA8 copy holds exactly: every field unorm (or padding) of 8 bits at most
(defmacro define-a8r-format-ok ()
  (let ((codes nil))
    (dolist (f *texfmts*)
      (when (and (member :color (tf-usage f)) (not (tf-host f)) (tf-words f)
                 (every (lambda (w)
                          (every (lambda (fl)
                                   (and (consp fl) (<= (second fl) 8)
                                        (member (symbol-name (third fl)) '("UNORM" "X" "PAD") :test #'string=)))
                                 (cdr w)))
                        (tf-words f)))
        (pushnew (tf-code f) codes)))
    `(defun a8r-format-ok (code)
       "1 when guest colour format CODE is one an RGBA8 copy holds exactly"
       (declare (type u32 code))
       (case code (,(sort codes #'<) 1) (otherwise 0)))))
(define-a8r-format-ok)

(defun a8r-colour-ok (slot)
  "1 when colour surface SLOT's format is one an RGBA8 copy holds exactly"
  (declare (type u32 slot))
  (a8r-format-ok (aref *sw-sf-format* slot)))

(defun a8r-surface (slot depth)
  "the copy of surface SLOT (DEPTH 1: its D32 buffer) made when missing -> 1, or 0 when there is no room"
  (declare (type u32 slot depth))
  (let* ((w (aref *sw-sf-width* slot)) (h (aref *sw-sf-height* slot))
         (size (if (= depth 1) (* (logand (+ (* 4 w) 255) (lognot 255)) (logand (+ h 31) (lognot 31)))
                   (* (logand (+ (* 4 w) 63) (lognot 63)) h))))
    (declare (type u32 w h size))
    (when (/= (aref *a8r-sf-size* slot) size)
      (if (= depth 1)
          (progn (when (> (+ *a8r-depth-next* size) +a8r-depth-bytes+) (setq *a8r-depth-next* 0))
                 (setf (aref *a8r-sf-at* slot) *a8r-depth-next*) (setq *a8r-depth-next* (+ *a8r-depth-next* size))
                 (setf (aref *a8r-sf-zclear* slot) 1))
          (progn (when (> (+ *a8r-surf-next* size) +a8r-surf-bytes+) (setq *a8r-surf-next* 0))
                 (setf (aref *a8r-sf-at* slot) *a8r-surf-next*) (setq *a8r-surf-next* (+ *a8r-surf-next* size))
                 (setf (aref *a8r-sf-gpu* slot) 0)))
      (setf (aref *a8r-sf-size* slot) size))
    (if (> size (if (= depth 1) +a8r-depth-bytes+ +a8r-surf-bytes+)) 0 1)))

(defun a8r-pitch (slot) (declare (type u32 slot)) (logand (+ (* 4 (aref *sw-sf-width* slot)) 63) (lognot 63)))

(defun a8r-upload (slot)
  "colour surface SLOT's floats into its RGBA8 copy"
  (declare (type u32 slot))
  (let ((m (aref (isa.adreno::kmd-map *a8r-k*) 4)) (w (aref *sw-sf-width* slot)) (h (aref *sw-sf-height* slot))
        (base (aref *sw-sf-base* slot)) (pitch (a8r-pitch slot)) (at (aref *a8r-sf-at* slot)))
    (declare (type u32 m w h base pitch at))
    (dotimes (y h)
      (dotimes (x w)
        (let ((p (+ base (* 4 (+ (* y w) x)))))
          (declare (type u32 p))
          (isa.adreno::host-adreno-map-write32
           m (+ at (* y pitch) (* 4 x))
           (logior (sw-unorm-int (aref *sw-color* p) 8) (ash (sw-unorm-int (aref *sw-color* (+ p 1)) 8) 8)
                   (ash (sw-unorm-int (aref *sw-color* (+ p 2)) 8) 16) (ash (sw-unorm-int (aref *sw-color* (+ p 3)) 8) 24))))))))

(defun a8r-download (slot)
  "colour surface SLOT's RGBA8 copy into its floats"
  (declare (type u32 slot))
  (let ((m (aref (isa.adreno::kmd-map *a8r-k*) 4)) (w (aref *sw-sf-width* slot)) (h (aref *sw-sf-height* slot))
        (base (aref *sw-sf-base* slot)) (pitch (a8r-pitch slot)) (at (aref *a8r-sf-at* slot)))
    (declare (type u32 m w h base pitch at))
    (dotimes (y h)
      (dotimes (x w)
        (let ((v (isa.adreno::host-adreno-map-read32 m (+ at (* y pitch) (* 4 x)))) (p (+ base (* 4 (+ (* y w) x)))))
          (declare (type u32 v p))
          (dotimes (c 4) (setf (aref *sw-color* (+ p c)) (/ (float (ldb (byte 8 (* 8 c)) v) 1.0) 255.0))))))))

(defun present-sw-gpu-sync ()
  "every colour surface the GPU holds downloaded: the CPU is to read or write it"
  (when (= *a8r-state* 1)
    (dotimes (i 16)
      (when (= (aref *a8r-sf-gpu* i) 1)
        (if (= (aref *a8r-sf-inplace* i) 1) (progn (a8r-sync-guest i 2) (a8r-load-guest i)) (a8r-download i))
        (setf (aref *a8r-sf-gpu* i) 0))))
  nil)

(defun present-sw-gpu-cleared ()
  "the CPU just cleared the draw's surfaces: its depth surface is cleared on the GPU before its next GPU draw"
  (when (and (= *a8r-state* 1) (< *sw-dslot* 16))
    (setf (aref *a8r-sf-zclear* *sw-dslot*) 1 (aref *a8r-sf-zgpu* *sw-dslot*) 0))
  nil)

;;; ---- the draw's state

(defun a8r-factor (f)
  "a gfx blend factor as the Adreno's, or 255"
  (declare (type u32 f))
  (case f (0 0) (1 1) (2 4) (3 5) (4 8) (5 9) (6 6) (7 7) (8 10) (9 11) (14 16) (15 20) (16 21) (17 22) (18 23)
    (otherwise 255)))

(defun a8r-op (o)
  "a gfx blend operation as the Adreno's, or 255"
  (declare (type u32 o))
  (case o (0 0) (1 1) (2 2) (3 3) (4 4) (otherwise 255)))

(defun a8r-blend ()
  "target 0's blending as RB_MRT BLEND_CONTROL, 0 for none, or #xFFFFFFFF when the Adreno has no form of it"
  (if (= (aref *sw-blend-on* 0) 0)
      0
      (let ((sc (a8r-factor (aref *sw-blend* 0))) (dc (a8r-factor (aref *sw-blend* 1))) (oc (a8r-op (aref *sw-blend* 2)))
            (sa (a8r-factor (aref *sw-blend* 3))) (da (a8r-factor (aref *sw-blend* 4))) (oa (a8r-op (aref *sw-blend* 5))))
        (declare (type u32 sc dc oc sa da oa))
        (if (or (= sc 255) (= dc 255) (= oc 255) (= sa 255) (= da 255) (= oa 255))
            #xFFFFFFFF
            (logior sc (ash oc 5) (ash dc 8) (ash sa 16) (ash oa 21) (ash da 24))))))

(defun a8r-why (r) (declare (type u32 r)) (setf (aref *a8r-why* r) (+ (aref *a8r-why* r) 1)) 0)

(defun a8r-takeable ()
  "the reason the draw is the CPU's, or #xFF when the Adreno takes it"
  (cond ((/= *sw-ncolor* 1) +a8r-r-targets+)
        ((= (a8r-colour-ok (aref *sw-cslot* 0)) 0) +a8r-r-format+)
        ((or (= *sw-stencil-test* 1) (= *sw-alpha-test* 1) (= *sw-logic* 1) (/= (aref *sw-wmask* 0) 15)) +a8r-r-state+)
        ((= (a8r-blend) #xFFFFFFFF) +a8r-r-blend+)
        (t (let ((r #xFF))
             (declare (type u32 r))
             (dotimes (i *sw-ntri*) (unless (= (aref *sw-tkind* i) 0) (setq r +a8r-r-kind+)))
             r))))

;;; ---- textures: each unit on, decoded at level 0 into RGBA8, with its sampler

(defun a8r-wrap (a)
  "a gfx address mode as the a6xx's clamp"
  (declare (type u32 a))
  (case a (0 0) (1 2) (2 1) (3 3) (4 4) (otherwise 0)))

(defun a8r-textures ()
  "units 0 .. 7 that are on into bo 6 and their descriptors into bo 3 -> 1, or 0 (a unit the Adreno does not take)"
  (let ((tm (aref (isa.adreno::kmd-map *a8r-k*) 6)) (dm (aref (isa.adreno::kmd-map *a8r-k*) 3)) (next 0))
    (declare (type u32 tm dm next))
    (dotimes (u 8)
      (when (= (aref *sw-tx-on* u) 1)
        (let* ((w (max 1 (aref *sw-tx-width* u))) (h (max 1 (aref *sw-tx-height* u)))
               (pitch (logand (+ (* 4 w) 63) (lognot 63))))
          (declare (type u32 w h pitch))
          (when (or (/= (aref *sw-tx-kind* u) (gfx-code shade-dim dim-2d)) (= (aref *sw-tx-unnorm* u) 1)
                    (> (+ next (* pitch h)) +a8r-tex-bytes+) (> w 4096) (> h 4096))
            (return-from a8r-textures 0))
          (dotimes (y h)
            (dotimes (x w)
              (let ((v (sw-texel u 0 w h x y)))
                (declare (type (unsigned-byte 128) v))
                (isa.adreno::host-adreno-map-write32
                 tm (+ next (* y pitch) (* 4 x))
                 (logior (sw-unorm-int (bits-f32 (vec4-ref v 0)) 8) (ash (sw-unorm-int (bits-f32 (vec4-ref v 1)) 8) 8)
                         (ash (sw-unorm-int (bits-f32 (vec4-ref v 2)) 8) 16)
                         (ash (sw-unorm-int (bits-f32 (vec4-ref v 3)) 8) 24))))))
          (unless (and (= (isa.adreno::adreno-texture-descriptor dm (* 64 u) (+ (aref (isa.adreno::kmd-iova *a8r-k*) 6) next)
                                                                   w h pitch) 1)
                       (= (isa.adreno::adreno-sampler-descriptor dm (* 64 (+ 8 u))
                                                                 (if (= (aref *sw-tx-mag* u) (gfx-code filter nearest)) 0 1)
                                                                 (a8r-wrap (aref *sw-tx-addr-u* u))
                                                                 (a8r-wrap (aref *sw-tx-addr-v* u))) 1))
            (return-from a8r-textures 0))
          (setq next (+ next (logand (+ (* pitch h) 63) (lognot 63)))))))
    1))

;;; ---- the fragment program

(defun a8r-program (gfx)
  "the draw's fragment program uploaded (found by its hash or compiled) -> its index, or #xFFFFFFFF"
  (declare (type gfx gfx))
  (let ((h (present-a8-fragment-hash gfx)))
    (declare (type u64 h))
    (when (= h 0) (return-from a8r-program #xFFFFFFFF))
    ;; a program refused before is kept with no instructions: still refused, never drawn
    (dotimes (i *a8r-nprog*)
      (when (= (aref *a8r-p-hash* i) h) (return-from a8r-program (if (= (aref *a8r-p-n* i) 0) #xFFFFFFFF i))))
    (let ((n (present-a8-fragment-compile gfx)))
      (declare (type u32 n))
      (when (= n 0)
        ;; a refusal is kept too: the same program is not compiled again
        (setq n 0))
      (when (or (>= *a8r-nprog* +a8r-programs+) (> (+ *a8r-prog-next* (* 8 (+ n 64))) +a8r-prog-bytes+))
        (setq *a8r-nprog* 0 *a8r-prog-next* 4096))
      (let ((i *a8r-nprog*) (pm (aref (isa.adreno::kmd-map *a8r-k*) 1)) (at *a8r-prog-next*))
        (declare (type u32 i pm at))
        (setf (aref *a8r-p-hash* i) h (aref *a8r-p-at* i) at (aref *a8r-p-n* i) n
              (aref *a8r-p-regs* i) isel::*ad-footprint* (aref *a8r-p-stack* i) (max 2 (+ isel::*ad-stack* 1))
              (aref *a8r-p-quad* i) isel::*ad-full-quad* (aref *a8r-p-cbn* i) (if (= n 0) 0 isel::*ad-cb-n*))
        (dotimes (j (aref *a8r-p-cbn* i)) (setf (aref *a8r-p-cb* (+ (* 1008 i) j)) (aref isel::*ad-cb-src* j)))
        (dotimes (j (if (= n 0) 0 (+ n 64)))
          (let ((wd (if (< j n) (aref isel::*ad-code* j) 0)))
            (declare (type u64 wd))
            (isa.adreno::host-adreno-map-write32 pm (+ at (* 8 j)) (ldb (byte 32 0) wd))
            (isa.adreno::host-adreno-map-write32 pm (+ at (* 8 j) 4) (ldb (byte 32 32) wd))))
        (setq *a8r-nprog* (+ i 1) *a8r-prog-next* (+ at (logand (+ (* 8 (+ n 64)) 63) (lognot 63))))
        (if (= n 0) #xFFFFFFFF i)))))

;;; ---- the vertices: three a triangle, the position and the draw's varyings

(defun a8r-vertices (nvary)
  "the triangles' vertices into bo 2 -> their count, or 0 when they do not fit"
  (declare (type u32 nvary))
  (let ((m (aref (isa.adreno::kmd-map *a8r-k*) 2)) (stride (* 16 (+ nvary 1))) (k 0))
    (declare (type u32 m stride k))
    (when (> (* 3 *sw-ntri* stride) +a8r-vtx-bytes+) (return-from a8r-vertices 0))
    (dotimes (i *sw-ntri*)
      (dotimes (c 3)
        (let ((r (case c (0 (aref *sw-ta* i)) (1 (aref *sw-tb* i)) (t (aref *sw-tc* i)))) (at (* k stride)))
          (declare (type u32 r at))
          (dotimes (j 4) (isa.adreno::host-adreno-map-write32 m (+ at (* 4 j)) (f32-bits (sw-v r j))))
          (dotimes (s nvary)
            (let ((v (present-a8-varying s)))
              (declare (type u32 v))
              (dotimes (j 4)
                (isa.adreno::host-adreno-map-write32 m (+ at 16 (* 16 s) (* 4 j))
                                                     (cond ((= v 16) (f32-bits (sw-v r 3)))
                                                           ((> v 16) 0)
                                                           (t (f32-bits (sw-v r (+ 4 (* 4 v) j)))))))))
          (setq k (+ k 1)))))
    k))

(defun a8r-nvary ()
  "the draw's varyings the pair places"
  (let ((n 0))
    (declare (type u32 n))
    (loop (when (or (>= n +a8r-nvary-max+) (= (present-a8-varying n) 255)) (return n)) (setq n (+ n 1)))))

;;; ---- the draw

(defun a8r-depth-clear (gfx slot zslot at scratch)
  "depth surface ZSLOT cleared on the GPU to its CPU copy's first value, a quad at that depth with the test ALWAYS
   -> the dword after the commands, or 0"
  (declare (type gfx gfx) (type u32 slot zslot at) (type (unsigned-byte 64) scratch) (ignorable gfx))
  (let* ((w0 (aref *sw-depth* (aref *sw-sf-base* zslot)))
         (z (if (= *sw-dfloat* 1) (bits-f32 w0) (/ (float w0 1.0) (float (- (ash 1 *sw-dbits*) 1) 1.0))))
         (vm (aref (isa.adreno::kmd-map *a8r-k*) 2)) (q (- +a8r-vtx-bytes+ 192)) (iova (isa.adreno::kmd-iova *a8r-k*)))
    (declare (type single-float z) (type u32 w0 vm q))
    (dotimes (v 6)
      (let ((x (if (or (= v 1) (= v 4) (= v 5)) 1.0 -1.0)) (y (if (or (= v 2) (= v 3) (= v 5)) 1.0 -1.0)))
        (declare (type single-float x y))
        (isa.adreno::host-adreno-map-write32 vm (+ q (* 32 v)) (f32-bits x))
        (isa.adreno::host-adreno-map-write32 vm (+ q (* 32 v) 4) (f32-bits y))
        (isa.adreno::host-adreno-map-write32 vm (+ q (* 32 v) 8) (f32-bits z))
        (isa.adreno::host-adreno-map-write32 vm (+ q (* 32 v) 12) (f32-bits 1.0))))
    ;; colour writes off would need a mask: the quad writes colour too, so it runs before the target's upload
    (let ((st *a8r-st-clear*) (dz (aref *a8r-sf-at* zslot)))
      (declare (type (simple-array u32 (16)) st) (type u32 dz))
      (dotimes (i 16) (setf (aref st i) 0))
      (setf (aref st isa.adreno::+adr-st-func+) 8 (aref st isa.adreno::+adr-st-write+) 1
            (aref st isa.adreno::+adr-st-lo+) (ldb (byte 32 0) (+ (aref iova 5) dz))
            (aref st isa.adreno::+adr-st-hi+) (ldb (byte 32 32) (+ (aref iova 5) dz))
            (aref st isa.adreno::+adr-st-pitch+) (logand (+ (* 4 (aref *sw-sf-width* zslot)) 255) (lognot 255))
            (aref st isa.adreno::+adr-st-rows+) (logand (+ (aref *sw-sf-height* zslot) 31) (lognot 31)))
      (isa.adreno::adreno-draw *a8r-k* at scratch (+ (aref iova 4) (aref *a8r-sf-at* slot)) (a8r-pitch slot)
                               (aref *sw-sf-width* slot) (aref *sw-sf-height* slot) (+ (aref iova 2) q) 6 1
                               (aref iova 1) *a8r-vs-n* (aref iova 1) 16 2 0 0 4 isa.adreno::*adr-no-consts* 0 0 0 st))))

(defun present-sw-gpu-draw (gfx)
  "the assembled triangles drawn by the Adreno -> 1, or 0: the CPU's tiles (the targets downloaded first)"
  (declare (type gfx gfx))
  (when (= *a8r-state* 0) (a8r-open))
  (when (/= *a8r-state* 1) (a8r-why +a8r-r-off+) (return-from present-sw-gpu-draw 0))
  (let ((r (a8r-takeable)) (prog #xFFFFFFFF) (slot (aref *sw-cslot* 0)) (zslot *sw-dslot*))
    (declare (type u32 r prog slot zslot))
    (when (= r #xFF)
      (setq prog (a8r-program gfx))
      (cond ((= prog #xFFFFFFFF) (setq r +a8r-r-program+))
            ((= (a8r-textures) 0) (setq r +a8r-r-texture+))
            ((or (= (a8r-surface slot 0) 0) (and (< zslot 16) (= (a8r-surface zslot 1) 0))) (setq r +a8r-r-room+))))
    (unless (= r #xFF)
      ;; the CPU draws: the surfaces it reads come back first; a depth surface the GPU drew is not carried
      (a8r-why r)
      (present-sw-gpu-sync)
      (when (and (< zslot 16) (= (aref *a8r-sf-zgpu* zslot) 1))
        (setf (aref *a8r-sf-zgpu* zslot) 0)
        (setq *a8r-zlost* (+ *a8r-zlost* 1)))
      (return-from present-sw-gpu-draw 0))
    (let* ((iova (isa.adreno::kmd-iova *a8r-k*)) (scratch (+ (aref iova 0) (- +a8r-cmd-bytes+ 64)))
           (at (isa.adreno::adreno-present-init *a8r-k* scratch)) (nvary (a8r-nvary)) (count (a8r-vertices nvary))
           (st *a8r-st*) (blend (a8r-blend)) (zon (if (and (< zslot 16) (or (= *sw-depth-test* 1) (= *sw-depth-write* 1))) 1 0)))
      (declare (type u32 at nvary count blend zon))
      (when (= count 0) (a8r-why +a8r-r-room+) (present-sw-gpu-sync) (return-from present-sw-gpu-draw 0))
      ;; the depth buffer cleared first, then the target uploaded when the CPU holds it
      (when (and (= zon 1) (= (aref *a8r-sf-zclear* zslot) 1))
        (setq at (a8r-depth-clear gfx slot zslot at scratch))
        (setf (aref *a8r-sf-zclear* zslot) 0))
      ;; the target where the guest has it (its CPU floats stored there first), or the copy
      (setf (aref *a8r-sf-inplace* slot) (a8r-inplace-ok slot))
      (when (= (aref *a8r-sf-inplace* slot) 1)
        (let ((w (a8r-window slot)))
          (if (= w 8) (setf (aref *a8r-sf-inplace* slot) 0) (setf (aref *a8r-sf-win* slot) w))))
      (when (= (aref *a8r-sf-gpu* slot) 0)
        (if (= (aref *a8r-sf-inplace* slot) 1)
            (progn (a8r-store-guest slot) (a8r-sync-guest slot 1))
            (a8r-upload slot)))
      (dotimes (i 16) (setf (aref st i) 0))
      (when (= zon 1)
        (let ((dz (+ (aref iova 5) (aref *a8r-sf-at* zslot))))
          (declare (type (unsigned-byte 64) dz))
          (setf (aref st isa.adreno::+adr-st-func+) (+ 1 (if (= *sw-depth-test* 1) *sw-depth-cmp* 7))
                (aref st isa.adreno::+adr-st-write+) *sw-depth-write*
                (aref st isa.adreno::+adr-st-lo+) (ldb (byte 32 0) dz) (aref st isa.adreno::+adr-st-hi+) (ldb (byte 32 32) dz)
                (aref st isa.adreno::+adr-st-pitch+) (logand (+ (* 4 (aref *sw-sf-width* zslot)) 255) (lognot 255))
                (aref st isa.adreno::+adr-st-rows+) (logand (+ (aref *sw-sf-height* zslot) 31) (lognot 31)))))
      (setf (aref st isa.adreno::+adr-st-blend+) blend
            (aref st isa.adreno::+adr-st-view+) 1
            (aref st isa.adreno::+adr-st-xoff+) (f32-bits (+ *sw-vx* (* 0.5 *sw-vw*)))
            (aref st isa.adreno::+adr-st-xscale+) (f32-bits (* 0.5 *sw-vw*))
            (aref st isa.adreno::+adr-st-yoff+) (f32-bits (+ *sw-vy* (* 0.5 *sw-vh*)))
            (aref st isa.adreno::+adr-st-yscale+) (f32-bits (* 0.5 *sw-vh*))
            (aref st isa.adreno::+adr-st-zoff+) (f32-bits (if (= *sw-z-neg* 1) (* 0.5 (+ *sw-vf* *sw-vn*)) *sw-vn*))
            (aref st isa.adreno::+adr-st-zscale+) (f32-bits (if (= *sw-z-neg* 1) (* 0.5 (- *sw-vf* *sw-vn*)) (- *sw-vf* *sw-vn*)))
            (aref st isa.adreno::+adr-st-sc-tl+) (logior *sw-rx0* (ash *sw-ry0* 16))
            (aref st isa.adreno::+adr-st-sc-br+) (logior (- *sw-rx1* 1) (ash (- *sw-ry1* 1) 16)))
      ;; the program's constants: its bank words, after the 16 parameter words
      (let ((p prog))
        (declare (type u32 p))
        (present-a8-constants gfx #xFFFFFFFF)
        (dotimes (j (aref *a8r-p-cbn* p))
          (setf (aref *a8r-consts* (+ isel::+ad-cb-base+ j)) (present-a8-constants gfx (aref *a8r-p-cb* (+ (* 1008 p) j)))))
        (setq at (if (= at 0) 0
                     (isa.adreno::adreno-draw *a8r-k* at scratch
                                              (if (= (aref *a8r-sf-inplace* slot) 1)
                                                  (a8r-target-iova slot)
                                                  (+ (aref iova 4) (aref *a8r-sf-at* slot)))
                                              (if (= (aref *a8r-sf-inplace* slot) 1) (a8r-gpitch slot) (a8r-pitch slot))
                                              (aref *sw-sf-width* slot) (aref *sw-sf-height* slot) (aref iova 2) count nvary
                                              (aref iova 1) *a8r-vs-n* (+ (aref iova 1) (aref *a8r-p-at* p))
                                              (+ (aref *a8r-p-n* p) 64) (aref *a8r-p-regs* p) (aref *a8r-p-stack* p)
                                              (aref *a8r-p-quad* p) isel::+ad-fs-out+ *a8r-consts*
                                              (if (= (aref *a8r-p-cbn* p) 0) 0 (+ isel::+ad-cb-base+ (aref *a8r-p-cbn* p)))
                                              (if (= (aref *a8r-sf-inplace* slot) 1) 2 0) (aref iova 3) st))))
      (when (= (a8r-submit at) 0) (present-sw-gpu-sync) (return-from present-sw-gpu-draw 0))
      (setf (aref *a8r-sf-gpu* slot) 1)
      (when (and (= zon 1) (= *sw-depth-write* 1)) (setf (aref *a8r-sf-zgpu* zslot) 1))
      (setq *a8r-draws* (+ *a8r-draws* 1))
      1)))

(defun present-a8-summary ()
  "the GPU path's draws and the reasons the CPU drew the rest, one line"
  (host-write-string "present: the Adreno drew ") (host-write-udec *a8r-draws*) (host-write-string " draws; the CPU:")
  (dotimes (r 9)
    (unless (= (aref *a8r-why* r) 0)
      (host-write-string " ")
      (host-write-string (case r (0 "off") (1 "points or lines") (2 "targets") (3 "format") (4 "stencil, alpha test, logic or mask")
                           (5 "blend") (6 "texture") (7 "program") (t "room")))
      (host-write-string " ") (host-write-udec (aref *a8r-why* r))))
  (unless (= *a8r-zlost* 0)
    (host-write-string "; depth the CPU drew after the GPU, not carried: ") (host-write-udec *a8r-zlost*))
  (host-write-string (if (= *a8r-inplace* 1) "; in place, " "; into copies, "))
  (host-write-udec *a8r-wins-made*) (host-write-string " windows of guest memory mapped")
  (host-newline)
  nil)
