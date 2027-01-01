;;;; psml.lisp - libScePsml's MFSR (the PS5 Pro's machine-learning upscaler): on a PS5 it is not there.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The upscaler runs only in the PS5 Pro's mode ("Trinity"); the machine
;;;; is a PS5 (sceKernelIsTrinityMode 0, services.lisp), so scePsmlMfsrInit
;;;; answers NOT_TRINITY_MODE and every other function NOT_INITIALIZED: a
;;;; game takes its path without the upscaler. The library's state past
;;;; that is kept as on the Pro, so that its checks and sizes stay the
;;;; library's. The structures, results and error codes are KytyPS5's
;;;; src/libs/libPsml.cpp and src/graphics/guest_gpu/pssr.h [KYTYPS5]:
;;;;
;;;;   MemoryRequirements {u64 block size, u64 alignment, u64 block count}
;;;;   MemoryParameters   {u32 profile, u32 flags, DirectMemoryBlock *blocks, u64 block count}
;;;;   SharedParameters   {MemoryParameters; u64 virtual address}
;;;;   ContextParameters  {MemoryParameters; u16 width #x18, u16 height #x1A; ... void *shared #x38}
;;;;   CommandSpace       {u32 *cmd, u32 dwords #x8}
;;;;   DispatchParameters {u32 *output (a T#) at 0, u32 *color at 8, ...}
;;;;
;;;; Blocks are 2 MiB. Shared resources need (#x6200000, #x18200000 or
;;;; #x12200000 by profile 0..2, + #x600000) / 2 MiB blocks, a context one.
;;;; At most one shared resource and four contexts. A dispatch's packet is
;;;; a NOP of R #x1B, 53 dwords (the header, the 208-byte request); the
;;;; upscale itself (a compute job of the Pro's) is not described: the
;;;; packet written here is a NOP of the space's dwords, R 0, its body 0.
;;;; Handles are the library's own numbers, not memory. The versions of a
;;;; call (900, 800M3, From2023July, 1100) are KytyPS5's: the context
;;;; requirement alike, a context fixed (4K, or 8K for profile 1), private
;;;; or on the shared resources. MFSR 2 (scePsmlMfsr2*) is the section at
;;;; the end, with its own state.

(in-package :sys.ps5)

(defconstant +psml-trinity+ 0)                     ; the machine: a PS5, not a Pro
(defconstant +psml-not-initialized+ #x8A810001)
(defconstant +psml-already-initialized+ #x8A810002)
(defconstant +psml-too-many-contexts+ #x8A810004)
(defconstant +psml-invalid-context+ #x8A810005)
(defconstant +psml-command-buffer-full+ #x8A810006)
(defconstant +psml-command-buffer-bad+ #x8A810007)
(defconstant +psml-insufficient-buffer+ #x8A810008)
(defconstant +psml-argument-null+ #x8A810009)
(defconstant +psml-texture-null+ #x8A81000A)
(defconstant +psml-invalid-parameter+ #x8A81000D)
(defconstant +psml-unsupported-render-size+ #x8A81000E)
(defconstant +psml-not-trinity-mode+ #x8A810012)
(defconstant +psml-unsupported-output-size+ #x8A810013)
(defconstant +psml-invalid-shared-resources+ #x8A810014)
(defconstant +psml-too-many-shared-resources+ #x8A810015)
(defconstant +psml-block+ #x200000)
(defconstant +psml-packet-dwords+ 53)
(defconstant +psml-shared-handle+ #x50534D4C0100)  ; "PSML" and the shared resource
(defconstant +psml-context-handle+ #x50534D4C0200) ; + 1 .. 4: the contexts

(declaim (type u8 *psml-init* *psml-shared* *psml-shared-users*)
         (type (simple-array u8 (4)) *psml-ctx-used* *psml-ctx-shared*)
         (type (simple-array u32 (4)) *psml-ctx-width* *psml-ctx-height*))
(defparameter *psml-init* 0)
(defparameter *psml-shared* 0)
(defparameter *psml-shared-users* 0)
(defparameter *psml-ctx-used* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *psml-ctx-shared* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *psml-ctx-width* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *psml-ctx-height* (make-array 4 :element-type 'u32 :initial-element 0))

(defun psml-shared-blocks (profile)
  "the 2 MiB blocks shared resources of PROFILE need, 0: no such profile"
  (declare (type u64 profile))
  (case profile (0 (floor (+ #x6200000 #x600000) +psml-block+)) (1 (floor (+ #x18200000 #x600000) +psml-block+))
    (2 (floor (+ #x12200000 #x600000) +psml-block+)) (otherwise 0)))

(defun psml-requirements (out blocks)
  (declare (type u64 out blocks))
  (mem-write 64 out +psml-block+ :le) (mem-write 64 (+ out 8) +psml-block+ :le) (mem-write 64 (+ out 16) blocks :le)
  0)

(defun psml-context (ctx)
  "the slot (0 .. 3) of context handle CTX, or 4: none"
  (declare (type u64 ctx))
  (let ((i (- ctx (+ +psml-context-handle+ 1))))
    (if (and (>= ctx (+ +psml-context-handle+ 1)) (< i 4) (= (aref *psml-ctx-used* i) 1)) i 4)))

(defhle "libScePsml" "scePsmlMfsrInit" :ret :i32 :args ()
  (cond ((= +psml-trinity+ 0) +psml-not-trinity-mode+)
        ((= *psml-init* 1) +psml-already-initialized+)
        (t (setq *psml-init* 1) 0)))

;; (MemoryRequirements *out, const MemoryParameters *) -> 0
(defhle "libScePsml" "scePsmlMfsrGetSharedResourcesInitRequirement" :ret :i32 :args ((out :addr) (params :addr))
  (cond ((= *psml-init* 0) +psml-not-initialized+)
        ((or (= out 0) (= params 0)) +psml-argument-null+)
        ((= (psml-shared-blocks (mem-read 32 params :le)) 0) +psml-invalid-parameter+)
        (t (psml-requirements out (psml-shared-blocks (mem-read 32 params :le))))))

;; (void **out, const SharedParameters *) -> 0: no flags, the blocks the profile needs, one at a time
(defhle "libScePsml" "scePsmlMfsrCreateSharedResources" :ret :i32 :args ((out :addr) (params :addr))
  (cond ((= *psml-init* 0) +psml-not-initialized+)
        ((or (= out 0) (= params 0) (= (mem-read 64 (+ params 8) :le) 0)) +psml-argument-null+)
        ((or (= (psml-shared-blocks (mem-read 32 params :le)) 0) (/= (mem-read 32 (+ params 4) :le) 0))
         +psml-invalid-parameter+)
        ((< (mem-read 64 (+ params #x10) :le) (psml-shared-blocks (mem-read 32 params :le))) +psml-insufficient-buffer+)
        ((= *psml-shared* 1) +psml-too-many-shared-resources+)
        (t (setq *psml-shared* 1 *psml-shared-users* 0) (mem-write 64 out +psml-shared-handle+ :le) 0)))

;; (shared) -> 0; a context still on it: invalid context
(defhle "libScePsml" "scePsmlMfsrReleaseSharedResources" :ret :i32 :args ((res :addr))
  (cond ((= *psml-init* 0) +psml-not-initialized+)
        ((or (= *psml-shared* 0) (/= res +psml-shared-handle+)) +psml-invalid-shared-resources+)
        ((/= *psml-shared-users* 0) +psml-invalid-context+)
        (t (setq *psml-shared* 0) 0)))

;; (MemoryRequirements *out, const ContextParameters *) -> 0: one block. Every version of the call
;; answers alike ([KYTYPS5] GetContextRequirements, by five NIDs)
(defun psml-context-requirement (out params)
  (declare (type u64 out params))
  (cond ((= *psml-init* 0) +psml-not-initialized+)
        ((or (= out 0) (= params 0)) +psml-argument-null+)
        (t (psml-requirements out 1))))
(defhle "libScePsml" "scePsmlMfsrGetContextBufferRequirement" :ret :i32 :args ((out :addr) (params :addr)) (psml-context-requirement out params))
(defhle "libScePsml" "scePsmlMfsrGetContextBufferRequirementFrom2023July" :ret :i32 :args ((out :addr) (params :addr)) (psml-context-requirement out params))
(defhle "libScePsml" "scePsmlMfsrGetContextBufferRequirement800M3" :ret :i32 :args ((out :addr) (params :addr)) (psml-context-requirement out params))
(defhle "libScePsml" "scePsmlMfsrGetContextBufferRequirement800M3_2" :ret :i32 :args ((out :addr) (params :addr)) (psml-context-requirement out params))
(defhle "libScePsml" "scePsmlMfsrGetContextBufferRequirement1100" :ret :i32 :args ((out :addr) (params :addr)) (psml-context-requirement out params))

(defun psml-create-context (out mem w h shared use-shared)
  "a context of W x H (1 .. 16384 each way) from the MemoryParameters at MEM, on the shared resources
SHARED when USE-SHARED is 1: [KYTYPS5] CreateContext"
  (declare (type u64 out mem w h shared use-shared))
  (let ((slot 4))
    (dotimes (i 4) (when (and (= slot 4) (= (aref *psml-ctx-used* i) 0)) (setq slot i)))
    (cond ((= *psml-init* 0) +psml-not-initialized+)
          ((or (= out 0) (= mem 0) (= (mem-read 64 (+ mem 8) :le) 0)) +psml-argument-null+)
          ((> (mem-read 32 mem :le) 2) +psml-invalid-parameter+)
          ((= (mem-read 64 (+ mem #x10) :le) 0) +psml-insufficient-buffer+)
          ((or (= w 0) (= h 0) (> w 16384) (> h 16384)) +psml-unsupported-output-size+)
          ((and (= use-shared 1) (or (= *psml-shared* 0) (/= shared +psml-shared-handle+)))
           +psml-invalid-shared-resources+)
          ((= slot 4) +psml-too-many-contexts+)
          (t (setf (aref *psml-ctx-used* slot) 1 (aref *psml-ctx-shared* slot) use-shared
                   (aref *psml-ctx-width* slot) w (aref *psml-ctx-height* slot) h)
             (when (= use-shared 1) (setq *psml-shared-users* (+ *psml-shared-users* 1)))
             (mem-write 64 out (+ +psml-context-handle+ 1 slot) :le)
             0))))

;; (void **out, const ContextParameters *) -> 0: a context of the output's size on the shared resources
;; ([KYTYPS5] CreateSharedContext)
(defun psml-shared-context (out params)
  (declare (type u64 out params))
  (if (= params 0)
      (psml-create-context out 0 0 0 0 1)
      (psml-create-context out params (mem-read 16 (+ params #x18) :le)
                           (mem-read 16 (+ params #x1A) :le) (mem-read 64 (+ params #x38) :le) 1)))
(defhle "libScePsml" "scePsmlMfsrCreateContext1100" :ret :i32 :args ((out :addr) (params :addr)) (psml-shared-context out params))
(defhle "libScePsml" "scePsmlMfsrCreateContext800M3_2" :ret :i32 :args ((out :addr) (params :addr)) (psml-shared-context out params))

;; (void **out, const ContextParameters *) -> 0: a context of its own, of the output's size
;; ([KYTYPS5] CreatePrivateContext)
(defhle "libScePsml" "scePsmlMfsrCreateContextFrom2023July" :ret :i32 :args ((out :addr) (params :addr))
  (if (= params 0)
      (psml-create-context out 0 0 0 0 0)
      (psml-create-context out params (mem-read 16 (+ params #x18) :le) (mem-read 16 (+ params #x1A) :le) 0 0)))

;; (void **out, const MemoryParameters *) -> 0: a context of its own of a fixed size, 7680 x 4320 for
;; profile 1, else 3840 x 2160 ([KYTYPS5] CreateFixedContext)
(defhle "libScePsml" "scePsmlMfsrCreateContext" :ret :i32 :args ((out :addr) (params :addr))
  (if (and (/= params 0) (= (mem-read 32 params :le) 1))
      (psml-create-context out params 7680 4320 0 0)
      (psml-create-context out params 3840 2160 0 0)))

(defhle "libScePsml" "scePsmlMfsrReleaseContext" :ret :i32 :args ((ctx :addr))
  (let ((i (psml-context ctx)))
    (cond ((= *psml-init* 0) +psml-not-initialized+)
          ((= i 4) +psml-invalid-context+)
          (t (when (= (aref *psml-ctx-shared* i) 1) (setq *psml-shared-users* (- *psml-shared-users* 1)))
             (setf (aref *psml-ctx-used* i) 0 (aref *psml-ctx-shared* i) 0)
             0))))

(defun psml-check-context (ctx)
  "0, or why context handle CTX is not one: [KYTYPS5] CheckContext"
  (declare (type u64 ctx))
  (cond ((= *psml-init* 0) +psml-not-initialized+)
        ((= (psml-context ctx) 4) +psml-invalid-context+)
        (t 0)))

;; (context, u32 *dwords) -> 0: 53
(defhle "libScePsml" "scePsmlMfsrGetDispatchMfsrPacketSizeInDwords" :ret :i32 :args ((ctx :addr) (out :addr))
  (cond ((/= (psml-check-context ctx) 0) (psml-check-context ctx))
        ((= out 0) +psml-argument-null+)
        (t (mem-write 32 out +psml-packet-dwords+ :le) 0)))

(defun psml-dispatch (ctx space params)
  "the space (53 .. #x4001 dwords) a NOP; the output and the colour input given. The textures' checks
(2D colour formats, the output R11G11B10 of the context's size) are not made"
  (declare (type u64 ctx space params))
  (cond ((/= (psml-check-context ctx) 0) (psml-check-context ctx))
        ((or (= space 0) (= params 0) (= (mem-read 64 space :le) 0)) +psml-argument-null+)
        ((< (mem-read 32 (+ space 8) :le) +psml-packet-dwords+) +psml-command-buffer-full+)
        ((> (mem-read 32 (+ space 8) :le) #x4001) +psml-command-buffer-bad+)
        ((or (= (mem-read 64 params :le) 0) (= (mem-read 64 (+ params 8) :le) 0)) +psml-texture-null+)
        (t (let ((p (mem-read 64 space :le)) (n (mem-read 32 (+ space 8) :le)))
             (mem-write 32 p (agc-pm4 n #x10) :le)
             (dotimes (i (1- n)) (mem-write 32 (+ p 4 (* 4 i)) 0 :le))
             0))))

;; (context, const CommandSpace *, const DispatchParameters *) -> 0. The version of 900 has the older
;; parameters ([KYTYPS5] LegacyDispatch): the output and the colour input at the same offsets, which are
;; all this HLE reads
(defhle "libScePsml" "scePsmlMfsrGetDispatchMfsrPacket1100" :ret :i32 :args ((ctx :addr) (space :addr) (params :addr)) (psml-dispatch ctx space params))
(defhle "libScePsml" "scePsmlMfsrGetDispatchMfsrPacket900" :ret :i32 :args ((ctx :addr) (space :addr) (params :addr)) (psml-dispatch ctx space params))

;; (context, float *bias, u32 width, u32 height) -> 0: log2(width / the context's width) - 1, the
;; render width against the output's ([KYTYPS5] GetMipmapBias)
(defhle "libScePsml" "scePsmlMfsrGetMipmapBias" :ret :i32 :args ((ctx :addr) (out :addr) (w :u32) (h :u32))
  (cond ((/= (psml-check-context ctx) 0) (psml-check-context ctx))
        ((= out 0) +psml-argument-null+)
        ((or (= (logand w #xFFFFFFFF) 0) (= (logand h #xFFFFFFFF) 0)) +psml-unsupported-render-size+)
        (t (let ((q (fdiv :f32 :rne (int-to-f :f32 :rne (logand w #xFFFFFFFF))
                          (int-to-f :f32 :rne (aref *psml-ctx-width* (psml-context ctx))))))
             (mem-write 32 out (fsub :f32 :rne (f32-bits (log (bits-f32 q) 2)) #x3F800000) :le)
             0))))

;; (context) -> 0 for a context, its error else. [KYTYPS5] binds these three NIDs to ValidateContext
;; (no capture is requested, none is in progress, no configuration is chosen)
(defhle "libScePsml" "scePsmlMfsrRequestCapture" :ret :i32 :args ((ctx :addr)) (psml-check-context ctx))
(defhle "libScePsml" "scePsmlMfsrIsCaptureInProgress" :ret :i32 :args ((ctx :addr)) (psml-check-context ctx))
(defhle "libScePsml" "scePsmlMfsrSelectConfig" :ret :i32 :args ((ctx :addr)) (psml-check-context ctx))

;;; ---- MFSR 2 ----------------------------------------------------------------------------------------
;;; The second upscaler, its own state and error codes ([KYTYPS5] libPsml.cpp, namespace Mfsr2):
;;;
;;;   SharedParameters  {MemoryParameters; u16 max width #x18, u16 max height #x1A, u32 reserved #x1C}
;;;   ContextParameters {u32 profile, u32 reserved, void *shared #x8, DirectMemoryBlock *blocks #x10,
;;;                      u64 block count #x18, char *name #x20, u16 width #x28, u16 height #x2A,
;;;                      u32 colour space #x2C}
;;;   DispatchParameters {u32 *output, *color, *motion, *depth, *exposure, *particle mask; f32
;;;                      pre-exposure #x30, u32 x, y, width #x3C, height #x40; ... u8 reset #x64,
;;;                      reserved #x65, encoding #x66, particle bits #x67; u32 flags #x68}
;;;
;;; Only profile 0; shared resources of 1 .. 7680 x 4320 (from 960 x 540) take 123 blocks, a context
;;; ceil((8 * w8 * h8 + #x7F00) / 2 MiB), w8 and h8 its size rounded up to 8. A dispatch's packets take
;;; #x800 dwords; written as the first version's (a NOP of the space, R 0, its body 0), the request
;;; not described. On a failed dispatch the space's first dword is a NOP of its size.

(defconstant +psml2-not-initialized+ #x8A8A0001)
(defconstant +psml2-already-initialized+ #x8A8A0002)
(defconstant +psml2-invalid-profile+ #x8A8A0003)
(defconstant +psml2-invalid-context+ #x8A8A0005)
(defconstant +psml2-command-buffer-corrupted+ #x8A8A0007)
(defconstant +psml2-argument-null+ #x8A8A0009)
(defconstant +psml2-texture-null+ #x8A8A000A)
(defconstant +psml2-invalid-parameter+ #x8A8A000D)
(defconstant +psml2-unsupported-render-size+ #x8A8A000E)
(defconstant +psml2-not-available+ #x8A8A0012)
(defconstant +psml2-invalid-shared-resources+ #x8A8A0014)
(defconstant +psml2-too-many-shared-resources+ #x8A8A0015)
(defconstant +psml2-shared-blocks+ 123)
(defconstant +psml2-dispatch-dwords+ #x800)
(defconstant +psml2-shared-handle+ #x50534D4C0300)
(defconstant +psml2-context-handle+ #x50534D4C0400) ; + 1 .. 4

(declaim (type u8 *psml2-init* *psml2-shared*)
         (type (simple-array u8 (4)) *psml2-ctx-used* *psml2-ctx-dispatched*)
         (type (simple-array u32 (4)) *psml2-ctx-width* *psml2-ctx-height*))
(defparameter *psml2-init* 0)
(defparameter *psml2-shared* 0)
(defparameter *psml2-ctx-used* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *psml2-ctx-dispatched* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *psml2-ctx-width* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *psml2-ctx-height* (make-array 4 :element-type 'u32 :initial-element 0))

(defun psml2-context (ctx)
  "the slot (0 .. 3) of context handle CTX, or 4: none"
  (declare (type u64 ctx))
  (let ((i (- ctx (+ +psml2-context-handle+ 1))))
    (if (and (>= ctx (+ +psml2-context-handle+ 1)) (< i 4) (= (aref *psml2-ctx-used* i) 1)) i 4)))

(defun psml2-check-shared (out params)
  (declare (type u64 out params))
  (cond ((or (= out 0) (= params 0)) +psml2-argument-null+)
        ((/= (mem-read 32 params :le) 0) +psml2-invalid-profile+)
        ((let ((w (mem-read 16 (+ params #x18) :le)) (h (mem-read 16 (+ params #x1A) :le)))
           (or (< w 960) (> w 7680) (< h 540) (> h 4320)))
         +psml2-invalid-parameter+)
        (t 0)))

(defun psml2-check-context-params (out params)
  (declare (type u64 out params))
  (cond ((or (= out 0) (= params 0)) +psml2-argument-null+)
        ((/= (mem-read 32 params :le) 0) +psml2-invalid-profile+)
        ((= (mem-read 64 (+ params 8) :le) 0) +psml2-invalid-shared-resources+)
        ((or (/= (mem-read 32 (+ params 4) :le) 0) (= (mem-read 16 (+ params #x28) :le) 0)
             (= (mem-read 16 (+ params #x2A) :le) 0) (>= (mem-read 32 (+ params #x2C) :le) 2))
         +psml2-invalid-parameter+)
        (t 0)))

(defun psml2-context-blocks (params)
  (declare (type u64 params))
  (let ((w (logand (+ (mem-read 16 (+ params #x28) :le) 7) #x1FFF8))
        (h (logand (+ (mem-read 16 (+ params #x2A) :le) 7) #x1FFF8)))
    (floor (+ (* 8 w h) #x7F00 (- +psml-block+ 1)) +psml-block+)))

(defhle "libScePsml" "scePsmlMfsr2Init" :ret :i32 :args ()
  (cond ((= *psml2-init* 1) +psml2-already-initialized+)
        ((= +psml-trinity+ 0) +psml2-not-available+)
        (t (setq *psml2-init* 1) 0)))

;; (MemoryRequirements *out, const SharedParameters *) -> 0: 123 blocks
(defhle "libScePsml" "scePsmlMfsr2GetSharedResourcesInitRequirement" :ret :i32 :args ((out :addr) (params :addr))
  (cond ((= *psml2-init* 0) +psml2-not-initialized+)
        ((/= (psml2-check-shared out params) 0) (psml2-check-shared out params))
        (t (psml-requirements out +psml2-shared-blocks+))))

;; (void **out, const SharedParameters *) -> 0: one at a time, of exactly 123 blocks
(defhle "libScePsml" "scePsmlMfsr2CreateSharedResources" :ret :i32 :args ((out :addr) (params :addr))
  (cond ((= *psml2-init* 0) +psml2-not-initialized+)
        ((= *psml2-shared* 1) +psml2-too-many-shared-resources+)
        ((/= (psml2-check-shared out params) 0) (psml2-check-shared out params))
        ((or (/= (mem-read 32 (+ params #x1C) :le) 0) (/= (mem-read 64 (+ params #x10) :le) +psml2-shared-blocks+))
         +psml2-invalid-parameter+)
        (t (setq *psml2-shared* 1) (mem-write 64 out +psml2-shared-handle+ :le) 0)))

;; (shared) -> 0, whatever the handle
(defhle "libScePsml" "scePsmlMfsr2ReleaseSharedResources" :ret :i32 :args ((res :addr))
  (progn res (if (= *psml2-init* 0) +psml2-not-initialized+ (progn (setq *psml2-shared* 0) 0))))

;; (MemoryRequirements *out, const ContextParameters *) -> 0
(defhle "libScePsml" "scePsmlMfsr2GetContextInitRequirement" :ret :i32 :args ((out :addr) (params :addr))
  (cond ((= *psml2-init* 0) +psml2-not-initialized+)
        ((/= (psml2-check-context-params out params) 0) (psml2-check-context-params out params))
        (t (psml-requirements out (psml2-context-blocks params)))))

;; (Context **out, const ContextParameters *) -> 0: four at most (past them KytyPS5's
;; TOO_MANY_SHARED_RESOURCES); the blocks given must be the count needed
(defhle "libScePsml" "scePsmlMfsr2CreateContext" :ret :i32 :args ((out :addr) (params :addr))
  (let ((slot 4))
    (dotimes (i 4) (when (and (= slot 4) (= (aref *psml2-ctx-used* i) 0)) (setq slot i)))
    (cond ((= *psml2-init* 0) +psml2-not-initialized+)
          ((= slot 4) +psml2-too-many-shared-resources+)
          ((/= (psml2-check-context-params out params) 0) (psml2-check-context-params out params))
          ((/= (mem-read 64 (+ params #x18) :le) (psml2-context-blocks params)) +psml2-invalid-parameter+)
          (t (setf (aref *psml2-ctx-used* slot) 1 (aref *psml2-ctx-dispatched* slot) 0
                   (aref *psml2-ctx-width* slot) (mem-read 16 (+ params #x28) :le)
                   (aref *psml2-ctx-height* slot) (mem-read 16 (+ params #x2A) :le))
             (mem-write 64 out (+ +psml2-context-handle+ 1 slot) :le)
             0))))

;; (context) -> 0. KytyPS5 does not check the handle; one that is not a context: INVALID_CONTEXT
(defhle "libScePsml" "scePsmlMfsr2ReleaseContext" :ret :i32 :args ((ctx :addr))
  (cond ((= *psml2-init* 0) +psml2-not-initialized+)
        ((= (psml2-context ctx) 4) +psml2-invalid-context+)
        (t (setf (aref *psml2-ctx-used* (psml2-context ctx)) 0) 0)))

;; (context, u32 *dwords) -> 0: #x800 (the context not read)
(defhle "libScePsml" "scePsmlMfsr2GetDispatchPacketsSizeInDwords" :ret :i32 :args ((ctx :addr) (out :addr))
  (progn ctx
         (cond ((= *psml2-init* 0) +psml2-not-initialized+)
               ((= out 0) +psml2-argument-null+)
               (t (mem-write 32 out +psml2-dispatch-dwords+ :le) 0))))

(defun psml2-bad-exposure (bits)
  "1: a pre-exposure that is not finite or not above 0"
  (declare (type u64 bits))
  (if (or (/= (logand bits #x80000000) 0) (= (logand bits #x7FFFFFFF) 0) (= (logand (ash bits -23) #xFF) #xFF)) 1 0))

(defun psml2-check-dispatch (slot space params)
  "[KYTYPS5] CheckDispatch, without the textures' descriptors' checks"
  (declare (type u64 slot space params))
  (cond ((= slot 4) +psml2-invalid-context+)
        ((= params 0) +psml2-argument-null+)
        ((/= (mem-read 8 (+ params #x65) :le) 0) +psml2-invalid-parameter+)
        ((= (mem-read 64 params :le) 0) +psml2-texture-null+)
        ((= (psml2-bad-exposure (mem-read 32 (+ params #x30) :le)) 1) +psml2-invalid-parameter+)
        ((let ((w (mem-read 32 (+ params #x3C) :le)) (h (mem-read 32 (+ params #x40) :le)))
           (or (= w 0) (= h 0) (> w (aref *psml2-ctx-width* slot)) (> h (aref *psml2-ctx-height* slot))))
         +psml2-unsupported-render-size+)
        ((= (mem-read 64 (+ params 8) :le) 0) +psml2-texture-null+)
        ((< (mem-read 32 (+ space 8) :le) +psml-packet-dwords+) +psml2-command-buffer-corrupted+)
        (t 0)))

;; (context, const CommandSpace *, const DispatchParameters *) -> 0: the space a NOP; the context's
;; first dispatch starts its history
(defhle "libScePsml" "scePsmlMfsr2GetDispatchPackets" :ret :i32 :args ((ctx :addr) (space :addr) (params :addr))
  (cond ((= *psml2-init* 0) +psml2-not-initialized+)
        ((or (= space 0) (= (mem-read 64 space :le) 0)) +psml2-argument-null+)
        (t (let* ((slot (psml2-context ctx)) (err (psml2-check-dispatch slot space params))
                  (p (mem-read 64 space :le)) (n (mem-read 32 (+ space 8) :le)))
             (declare (type u64 slot err p n))
             (cond ((/= err 0) (unless (= n 0) (mem-write 32 p (agc-pm4 n #x10) :le)) err)
                   (t (setf (aref *psml2-ctx-dispatched* slot) 1)
                      (mem-write 32 p (agc-pm4 n #x10) :le)
                      (dotimes (i (1- n)) (mem-write 32 (+ p 4 (* 4 i)) 0 :le))
                      0))))))

;;; ---- the debug library's switches ------------------------------------------------------------------
;;; libScePsml_debug's MFSR switches ([ANYPS5] core/libs/prx/libScePsml_debug/Export.cpp): each sets a
;;; feature of the upscaler and answers 0, its argument unread. Kept, not read: no upscale runs.

(declaim (type u8 *psml-specular-aa* *psml-features*))
(defparameter *psml-specular-aa* 0)
(defparameter *psml-features* 0)                   ; bit 0 quality 8K, bit 1 light weight

(defhle "libScePsml_debug" "scePsmlMfsrEnableSpecularAA" :ret :i32 :args ((on :u32)) (progn on (setq *psml-specular-aa* 1) 0))
(defhle "libScePsml_debug" "scePsmlMfsrEnableQuality8K" :ret :i32 :args ((on :u32)) (progn on (setq *psml-features* (logior *psml-features* 1)) 0))
(defhle "libScePsml_debug" "scePsmlMfsrEnableLightWeight" :ret :i32 :args ((on :u32)) (progn on (setq *psml-features* (logior *psml-features* 2)) 0))
