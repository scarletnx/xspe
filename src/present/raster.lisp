;;;; raster.lisp - Vulkan compute rasterizer backend: local memory image, upload blocks, SPIR-V pipelines, dispatches, readback, and picture hashes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Provides the PRESENT-RASTER-* compute primitives over Vulkan (host-vkp-raster-*) used by
;;;; host-neutral SX rasterizers: sxspr.lisp (PS1 psx-spans) and src/isel/gsvk.lisp (PS2 GS).
;;;;
;;;; The memory is an R16_UINT image (the PS1's halfwords) or R32_UINT image (the GS's words,
;;;; PRESENT-RASTER-MEMORY with 32): a run opens one. A barrier follows each dispatch
;;;; (PRESENT-RASTER-DISPATCH), so a dispatch sees all that the ones before it wrote.

(in-package :present)

(defconstant +raster-param-bytes+ 512)

(declaim (type u8 *vkr-memory* *vkr-bits*) (type u64 *vkr-dispatches*))
(defparameter *vkr-memory* 0)
(defparameter *vkr-bits* 16)
(defparameter *vkr-dispatches* 0)

;;; ---- page copies on Vulkan, as facts (src/core/bufplan.lisp) -------------------------------------
;;; The upload buffer's memory class (:upload-cached) is set at open from VK_MEMORY_PROPERTY_HOST_CACHED_BIT
;;; on the upload memory type (HOST-VKP-UPLOAD-CACHED). Both page uploads (gsm-mem -> upload) and readbacks
;;; (wb -> gsm-mem) have span copies (HOST-VKP-PUT-SPAN, HOST-VKP-GET-SPAN); the solver selects them over
;;; word-by-word calls in both classes.

(define-buffer-host :vk-pages
  :memories ((:host-wc :where :host :cpu :wc :gpu :remote)
             (:host-cached :where :host :cpu :cached :gpu :remote)
             (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :system) nil) ((:cpu :read :host-cached) nil) ((:cpu :write :host-wc) nil)
          ((:cpu :write :host-cached) nil) ((:cpu :write :system) nil) ((:call :ffi) nil))
  :classes (:upload-cached)
  :engines ((:cpu-copy) (:gpu-copy) (:gpu-compute))
  :in-flight 2)
(define-buffer :vk-pages gsm-mem :memory :system :writer :cpu :ring 1)
(define-buffer :vk-pages upload :memory (:if :upload-cached :host-cached :host-wc) :writer :cpu :ring 2)
(define-buffer :vk-pages wb :memory :host-cached :writer :gpu :ring 1)
(define-buffer-copy :vk-pages gs-pages-up :from gsm-mem :to upload :bytes (8192 4194304)
  :options ((:put32 :engine :cpu-copy
                    :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
            (:put-span :engine :cpu-copy
                       :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1))))
  :today :put32)
(define-buffer-copy :vk-pages gs-pages-back :from wb :to gsm-mem :bytes (8192 4194304)
  :options ((:get :engine :cpu-copy
                  :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
            (:get-span :engine :cpu-copy :available t
                       :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1))))
  :today :get)

;;; ---- pipelines and memory ------------------------------------------------------------------------

(defun present-raster-module-pipeline ()
  "the compute pipeline of the shader just built in *PRESENT-SPV* (SX-BEGIN ... SX-END) -> its handle, 0
   when the module is incomplete (a section full, an id past SX's table) or the device refuses it"
  (let ((m *present-spv*) (words *present-spv-words*) (a *present-arena*) (p *present*))
    (let ((n (isa.spirv:spv-finish m words #x00010000)))
      (if (= n 0)
          0
          (let ((code (vk-alloc a "uint32_t" n)))
            (if (= (vka-overflow a) 1)
                (progn (vka-reset a) 0)
                (progn
                  (dotimes (i n)
                    (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref words i)))
                  (let ((module (vk-emit-shader-module a (pr-device p) code (* 4 n))))
                    (vka-reset a)
                    (if (= module 0) 0 (host-vkp-raster-pipeline module))))))))))

(defun present-raster-memory (width height bits)
  "the rasterizer's memory, WIDTH x HEIGHT texels of BITS (16 or 32) bits, powers of two -> 0, or -1
   without a presenter, -2 when the device layer does not make it (it says why)"
  (declare (type u32 width height bits))
  (cond ((= (pr-open *present*) 0) -1)
        ((/= (host-vkp-raster-open width height bits) 0) -2)
        (t
         (setq *sx-mem-w* width *sx-mem-h* height *sx-mem-bits* bits
               *vkr-memory* 1 *vkr-bits* bits)
         (bufplan-set-class :vk-pages :upload-cached (host-vkp-upload-cached))
         0)))

;;; ---- parameter blocks, bulk data, output, and dispatch -------------------------------------------

(defun present-raster-block ()
  "the next parameter block in the upload buffer -> its offset; the frame is flushed first when full"
  (let ((p *present*))
    (present-frame p)
    (when (> (+ (pr-upload p) (* 2 +raster-param-bytes+)) (pr-upload-size p))
      (present-flush p)
      (present-frame p))
    (let ((at (logand (+ (pr-upload p) (- +raster-param-bytes+ 1)) (lognot (- +raster-param-bytes+ 1)))))
      (setf (pr-upload p) (+ at +raster-param-bytes+))
      at)))

(defun present-raster-block-data (bytes)
  "a parameter block followed by BYTES of data in the same chunk of the upload buffer, within the range
   a shader reaches (HOST-VKP-RASTER-DATA-RANGE) -> the block's offset (data at 1024 bytes past it:
   PRESENT-RASTER-DATA-WORD), or #xFFFFFFFF when BYTES are more than that range holds (said). BYTES 0: the
   block alone, +RASTER-PARAM-BYTES+ of the space as PRESENT-RASTER-BLOCK's (its binding's 1024 bytes in the chunk)"
  (declare (type u32 bytes))
  (let* ((p *present*) (need (+ 1024 bytes +raster-param-bytes+))
         (range (min (pr-upload-chunk p) (host-vkp-raster-data-range))))
    (when (> need range)
      (host-write-string "present: raster data of ") (host-write-udec bytes)
      (host-write-string " bytes with its block needs ") (host-write-udec need)
      (host-write-string " bytes of one upload chunk, of which a shader reaches ") (host-write-udec range)
      (host-write-string ": not drawn") (host-newline)
      (return-from present-raster-block-data #xFFFFFFFF))
    (present-frame p)
    (present-upload-room p need)
    (let ((at (logand (+ (pr-upload p) (- +raster-param-bytes+ 1)) (lognot (- +raster-param-bytes+ 1)))))
      (when (or (> (+ at need) (pr-upload-size p)) (> (+ (present-upload-local p at) need) range))
        ;; the next chunk's start, or a new frame's when there is none: within the range either way
        (if (< (pr-upload-size p) (pr-upload-total p))
            (present-upload-chunk-at p (pr-upload-size p))
            (progn (present-flush p) (present-frame p)))
        (setq at (logand (+ (pr-upload p) (- +raster-param-bytes+ 1)) (lognot (- +raster-param-bytes+ 1)))))
      (setf (pr-upload p) (if (= bytes 0) (+ at +raster-param-bytes+) (+ at 1024 bytes)))
      at)))

(defun present-raster-data-word (at)
  "the index, among the words of its chunk (a shader's (UP K)), of the first data word of the block at AT"
  (declare (type u32 at))
  (floor (present-upload-local *present* (+ at 1024)) 4))

(defun present-raster-output (w h)
  "the output picture, W x H RGBA8, that a shader writes with SX-OUT-WRITE -> its image number, 0 on failure"
  (declare (type u32 w h))
  (host-vkp-raster-output w h))

(defun present-raster-dispatch (pipeline at w h)
  "PIPELINE over W x H invocations (8 x 8 a workgroup; parameters :W and :H set) with the block at AT"
  (declare (type u64 pipeline) (type u32 at w h))
  (host-vkp-put32 (+ at 12) (wrap 32 w))
  (host-vkp-put32 (+ at 16) (wrap 32 h))
  (host-vkp-raster-dispatch pipeline at (floor (+ w 7) 8) (floor (+ h 7) 8))
  (setq *vkr-dispatches* (+ *vkr-dispatches* 1))
  nil)

;;; ---- upload, readback, and hashing ---------------------------------------------------------------

(defun present-raster-upload-begin (w h)
  "room for W x H texels in the upload buffer -> the offset to PUT16 (PUT32 in a 32-bit memory) them at
   (rows packed)"
  (declare (type u32 w h))
  (let* ((p *present*) (bytes (* (if (= *vkr-bits* 32) 4 2) w h)))
    (present-frame p)
    (when (> (+ (pr-upload p) bytes 16) (pr-upload-size p))
      (present-flush p)
      (present-frame p))
    (let ((at (logand (+ (pr-upload p) 15) (lognot 15))))
      (setf (pr-upload p) (+ at bytes))
      at)))

(defun present-raster-upload (x y w h at)
  "the texels put at AT into the memory's rectangle (X, Y, W, H)"
  (declare (type u32 x y w h at))
  (when (= *vkr-memory* 1)
    (host-vkp-raster-upload x y w h at))
  nil)

;; the presenter interface every GPU host gives (src/present/vdraster.lisp on the Voodoo,
;; src/present/amraster.lisp on amdgpu): upload/readback words, shader int64 support, diagnostics,
;; and picture hashing
(defmacro present-raster-int64-p () `(host-vkp-shader-int64))
(defun present-raster-module-failed (name)
  "say why shader NAME's SPIR-V module failed to build"
  (declare (type string name))
  (let ((m *present-spv*))
    (host-write-string "gsvk: the ") (host-write-string name)
    (host-write-string " shader was not built: its module has ")
    (host-write-udec (isa.spirv::spvm-code-n m)) (host-write-string " words of code, ")
    (host-write-udec (isa.spirv::spvm-types-n m)) (host-write-string " of types, ")
    (host-write-udec (isa.spirv::spvm-annot-n m)) (host-write-string " of decorations, overflow ")
    (host-write-udec (isa.spirv::spvm-overflow m)) (host-newline))
  nil)
(defmacro present-raster-put16 (at v) `(host-vkp-put16 ,at ,v))
(defmacro present-raster-put32 (at v) `(host-vkp-put32 ,at ,v))
(defmacro present-raster-put-words (at words from count) `(host-vkp-put-words ,at ,words ,from ,count))
(defun present-raster-put-span (at words from count)
  "copy COUNT 32-bit words from WORDS[FROM..] into the upload buffer at AT, via the plan of :vk-pages gs-pages-up"
  (declare (type u32 at from count) (type (simple-array (unsigned-byte 32) (262144)) words))
  (when (> count 0)
    (let ((bytes (wrap 64 (* (wrap 64 count) 4))))
      (declare (type u64 bytes))
      (bufplan-copy-case (:vk-pages gs-pages-up bytes)
        (:put32
         (dotimes (i count)
           (host-vkp-put32 (+ at (* i 4)) (aref words (+ from i))))
         (bufplan-count (:vk-pages gs-pages-up :put32) bytes))
        (:put-span
         (host-vkp-put-span at words from count)
         (bufplan-count (:vk-pages gs-pages-up :put-span) bytes)))))
  nil)
(defun present-raster-put-pages (at words from count)
  "copy COUNT 32-bit words of GS local memory (1048576 words) from WORDS[FROM..] into the upload buffer at AT,
   via the plan of :vk-pages gs-pages-up"
  (declare (type u32 at from count) (type (simple-array (unsigned-byte 32) (1048576)) words))
  (when (> count 0)
    (let ((bytes (wrap 64 (* (wrap 64 count) 4))))
      (declare (type u64 bytes))
      (bufplan-copy-case (:vk-pages gs-pages-up bytes)
        (:put32
         (dotimes (i count)
           (host-vkp-put32 (+ at (* i 4)) (aref words (+ from i))))
         (bufplan-count (:vk-pages gs-pages-up :put32) bytes))
        (:put-span
         (host-vkp-put-pages at words from count)
         (bufplan-count (:vk-pages gs-pages-up :put-span) bytes)))))
  nil)
(defmacro present-raster-put-span64 (at words from count) `(host-vkp-put-span64 ,at ,words ,from ,count))
(defmacro present-raster-get (at bytes) `(host-vkp-get ,at ,bytes))
(defun present-raster-get-span (at words from count)
  "copy COUNT 32-bit words from the write-back buffer at AT into WORDS[FROM..], via the plan of :vk-pages gs-pages-back"
  (declare (type u32 at from count) (type (simple-array (unsigned-byte 32) (1048576)) words))
  (when (> count 0)
    (let ((bytes (wrap 64 (* (wrap 64 count) 4))))
      (declare (type u64 bytes))
      (bufplan-copy-case (:vk-pages gs-pages-back bytes)
        (:get
         (dotimes (i count)
           (setf (aref words (+ from i)) (host-vkp-get (+ at (* i 4)) 4)))
         (bufplan-count (:vk-pages gs-pages-back :get) bytes))
        (:get-span
         (host-vkp-get-span at words from count)
         (bufplan-count (:vk-pages gs-pages-back :get-span) bytes)))))
  nil)
(defun present-raster-hash-rgb (image w h)
  "the 64-bit FNV-1a RGB hash of picture IMAGE (W x H), read back and waited for"
  (declare (type u32 image w h))
  (present-frame *present*)
  (if (/= (host-vkp-read-image image w h 0 4) 0)
      0
      (progn
        (present-flush *present*)
        (host-vkp-wait)
        (host-vkp-hash-rgb 0 (* w h)))))
(defun present-raster-hash-later (image w h)
  "defer the FNV-1a RGB hash of picture IMAGE (W x H) until its frame finishes -> 0, or -1"
  (declare (type u32 image w h))
  (present-frame *present*)
  (host-vkp-hash-later image w h))
(defun present-raster-hashes () (host-vkp-hashes))
(defun present-raster-hash-take () (host-vkp-hash-take))
(defun present-raster-hashes-settle ()
  "wait for every submitted frame so deferred hashes are ready"
  (present-flush *present*)
  (host-vkp-wait)
  nil)

(defun present-raster-read (x y w h)
  "the memory's rectangle into the write-back buffer, rows packed, and wait for it -> 0, or -1;
   then (host-vkp-get (* 2 i) 2) is halfword i (a 32-bit memory: (host-vkp-get (* 4 i) 4) word i)"
  (declare (type u32 x y w h))
  ;; the copy goes into a frame the presenter knows of, or PRESENT-FLUSH would not submit it: a read
  ;; right after another, with nothing drawn between, would give the first one's texels
  (present-frame *present*)
  (if (or (= *vkr-memory* 0) (/= (host-vkp-raster-read x y w h 0) 0))
      -1
      (progn
        (present-flush *present*)
        (host-vkp-wait)
        0)))
