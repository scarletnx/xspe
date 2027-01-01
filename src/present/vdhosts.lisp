;;;; vdhosts.lisp - the platform's screen for a picture in memory (the Voodoo's and the SGX's): a window, or offscreen.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A build whose GPU host is the Voodoo shows on the card when there is one (it drives the
;;;; monitor: src/isa/voodoo/display.lisp). With no card the reference Voodoo draws into memory,
;;;; and the presenter reads its front buffer back through the LFB and gives the picture to the
;;;; platform here, as the vulkan resolute's device layer shows Vulkan's frame: in a window, or
;;;; offscreen, kept for a shot and written as PPMs with <PREFIX>_PRESENT_DUMP. The resolute
;;;; tools/ctil/resolute/screen gives them on unix (its window is the sdl3 resolute's); the dos
;;;; resolute answers "no screen" (the card is the screen there). The reference bodies here are
;;;; offscreen with nothing kept.

(in-package :present)

;; When a platform defines its own Lisp screen layer before vdhosts.lisp (a8hosts.lisp on XSPE_GPU=adreno),
;; skip the screen resolute's DEFHOSTs and duplicate presenter struct, while still defining DEFINE-SCREEN-FRAME.
(defmacro %when-screen-resolute (&body body)
  (unless (fboundp 'host-scr-open)
    `(progn ,@body)))

(%when-screen-resolute
;; MODE 0 a window when a display is there, else offscreen; 1 a window; 2 offscreen -> 0, -2 no
;; window, -5 a display is there and the build has no window
(defhost host-scr-open ((width u32) (height u32) (mode u32)) s32 (if (= mode 1) -2 0))
;; the next picture is WIDTH x HEIGHT: the screen's memory for it (the window's own, in place) from here
(defhost host-scr-begin ((width u32) (height u32)) nil nil)
;; pixel I of the next picture: R in the low byte, alpha in the top; inline in the screen resolute's header, a
;; store into the window's memory in its pixel order
(defhost host-scr-put ((i u32) (rgba u32)) nil nil)
(storeless-hosts host-scr-put)
;; N pixels of the next picture from pixel I on, out of guest memory at EA: R G B A bytes, packed. One call a picture:
;; what a store of one pixel asks each time (is there room, whose memory is it) is asked once
(defhost host-scr-put-guest ((i u32) (ea u32) (n u32)) nil
  (dotimes (k n) (host-scr-put (wrap 32 (+ i k)) (mem-read 32 (wrap 32 (+ ea (* 4 k))) :le))))
;; the picture of WIDTH x HEIGHT (rows packed) shown -> 0, or -1
(defhost host-scr-show ((width u32) (height u32)) s32 0)
;; the address of the memory of the picture begun (HOST-SCR-BEGIN) when it takes N pixels in one span, rows packed
;; (the window's own, or the screen's): a presenter whose pixels are in memory of its own copies them there in one
;; pass (HOST-AMDGPU-MAP-TO-HOST) -> the address, or 0 when it does not (split between windows, smaller, or none).
;; The reference has no memory
(defhost host-scr-pix ((n u32)) u64 0)
;; the byte order that memory takes: 1 B G R X (a window whose pixels are so, CTIL_WIN_PIC), 0 R G B X; before a
;; picture is begun, the order the window takes (offscreen R G B X). The reference's is R G B X
(defhost host-scr-bgrx () u32 0)
;; display buffer BUF (0..7) of the machine's display memory (HOST-FMEM-DISPLAY), WIDTH x HEIGHT at EA, rows of
;; PITCH bytes, its pixels the DRM format FOURCC, shown in place: the window samples guest memory's own pages (a
;; dma-buf of them), no copy -> 1, or 0 when it is not (the build has no such way, the window refused it, or holds
;; it still): the caller then shows it as a picture. The reference shows nothing in place
(defhost host-scr-guest ((ea u32) (width u32) (height u32) (pitch u32) (fourcc u32) (buf u32)) s32 0)
;; 1 while the window holds display buffer BUF shown in place (it may read it still: the guest must not write it),
;; else 0. The reference holds nothing
(defhost host-scr-guest-held ((buf u32)) s32 0)
;; 1 when a window is open (not offscreen), else 0
(defhost host-scr-has-window () u32 0)
;; raw-GPU scanout target buffers (window.h: win_scanout_get / _show) and PRIME dma-buf import (win_dmabuf_import / _show / _idle)
(defhost host-scr-scanout-get ((i u32) (width u32) (height u32) (fourcc u32) (modifier u64)) s32
  (declare (ignore i width height fourcc modifier))
  -1)
(defhost host-scr-scanout-info ((i u32) (what u32)) u64
  (declare (ignore i what))
  0)
(defhost host-scr-scanout-show ((i u32) (acquire-fence-fd s32)) s32
  (declare (ignore i acquire-fence-fd))
  -1)
(defhost host-scr-dmabuf-import ((i u32) (fd s32) (width u32) (height u32) (stride u32) (offset u32) (fourcc u32) (modifier u64)) s32
  (declare (ignore i fd width height stride offset fourcc modifier))
  -1)
(defhost host-scr-dmabuf-show ((i u32) (acquire-fence-fd s32)) s32
  (declare (ignore i acquire-fence-fd))
  -1)
(defhost host-scr-dmabuf-idle ((i u32)) s32
  (declare (ignore i))
  1)
;; 1 once the window was asked to close
(defhost host-scr-poll () s32 0)
;; the last picture as a PPM file at PATH -> 0, or -1
(defhost host-scr-dump ((path string)) s32 -1)
(defhost host-scr-close () nil nil)

;; the shape on the television, W to H, of every picture shown from now on (PRESENT-VIDEO-MODE's aspect), for a window
;; that scales the picture itself: a console's dots are seldom square. 0 0: the picture's own pixels
(defhost host-scr-shape ((aspect-w u32) (aspect-h u32)) nil nil)
(storeless-hosts host-scr-shape)

;; the window's title, a character a call: 0 ends it, and the window takes it (the window state's title,
;; tools/ctil/resolute/window); offscreen it is dropped
(defhost host-scr-title ((c u32)) nil nil)
(storeless-hosts host-scr-title)

;; the same as the run layer names it (src/run/machine.lisp, as on Vulkan); the facts a Vulkan device has (its
;; name, the commit) are not the screen's to say
(defun host-vkp-title (c) (declare (type u32 c)) (host-scr-title c))
(defun host-vkp-title-fact (which) (declare (type u32 which) (ignore which)) nil)

;; what the run layer reads of the presenter for the title: open, and the frames shown (the frame files keep it);
;; the draws run, skipped and the uploads forgotten, for a pair over the neutral interface (src/sys/ps3/presentgen.lisp)
(defstruct (present (:conc-name pr-))
  (open 0 :type u1)
  (frames 0 :type u64)
  (draws 0 :type u32)
  (skipped 0 :type u32)
  (uploads 0 :type u32)
  (zpass-count 0 :type u1))
(declaim (type present *present*))
(defvar *present* (make-present))

(declaim (notinline present-pair-reset))
(defun present-pair-reset () nil)
(defmacro present-gpu-wait () nil)
(defmacro present-query-clear () nil)
(defmacro present-query-room () 0)
(defmacro present-query-mark () 0)
(defmacro present-query-mark-read (id)
  (declare (ignore id))
  0)
(defmacro present-query-marks-reset () nil)
(defmacro present-storage-fmtless-ok () 0)
(defmacro present-ensure-color-target (p address width height guest-fmt layout pitch tile-mode span)
  (declare (ignore p address width height guest-fmt layout pitch tile-mode span))
  0)
(defmacro present-ensure-depth-target (p address width height guest-fmt layout pitch tile-mode span)
  (declare (ignore p address width height guest-fmt layout pitch tile-mode span))
  0))

(defmacro maybe-touch-overlay (w h (idx col) &body body)
  "Composite touch controls over a W x H picture when :lib provides TOUCH-OVERLAY-PUT."
  (let ((sym (and (find-package :lib) (find-symbol "TOUCH-OVERLAY-PUT" :lib))))
    (if sym `(,sym ,w ,h (,idx ,col) ,@body) nil)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun scr-frame-sym (prefix fmt)
    (intern (format nil fmt (string-upcase (symbol-name prefix))) :present)))

(defmacro define-screen-frame (prefix &key
                                      max-w
                                      max-h
                                      max-pixels
                                      (shown-w 640)
                                      (shown-h 480)
                                      direct
                                      notinline-picture
                                      screen-w
                                      screen-h
                                      screen-mode
                                      screen-optional
                                      clamp-w
                                      clamp-h
                                      show-helper
                                      custom-show
                                      touch-overlay
                                      guest-in-place
                                      prof
                                      sw-zpass
                                      pair-summary
                                      raster-ring
                                      before-open
                                      after-open
                                      before-shot
                                      before-close
                                      close-device)
  "Declare the screen-backed presenter shell (state, open, poll, picture, show, shot, close)
   for a GPU host that shows pictures through vdhosts.lisp / a8hosts.lisp (host-scr-*)."
  (let* ((open-var (scr-frame-sym prefix "*~A-OPEN*"))
         (screen-var (scr-frame-sym prefix "*~A-SCREEN*"))
         (pic-w-var (scr-frame-sym prefix "*~A-PIC-W*"))
         (pic-h-var (scr-frame-sym prefix "*~A-PIC-H*"))
         (shown-w-var (scr-frame-sym prefix "*~A-SHOWN-W*"))
         (shown-h-var (scr-frame-sym prefix "*~A-SHOWN-H*"))
         (frames-var (scr-frame-sym prefix "*~A-FRAMES*"))
         (in-place-var (and guest-in-place (scr-frame-sym prefix "*~A-IN-PLACE*")))
         (pic-max-val (or max-pixels (* max-w max-h)))
         (pic-max-const (scr-frame-sym prefix "+~A-PIC-MAX+"))
         (pic-var (and (not direct) (scr-frame-sym prefix "*~A-PIC*")))
         (show-fn (or show-helper (scr-frame-sym prefix "~A-SCREEN-SHOW")))
         (ring-first (when raster-ring '((present-ring-shows))))
         (open-w (or screen-w 'width))
         (open-h (or screen-h 'height))
         (open-mode (or screen-mode '(logand mode 3)))
         (size-check (if max-h
                         `(or (= ,open-var 0) (= width 0) (= height 0) (> width ,max-w) (> height ,max-h))
                         `(or (= ,open-var 0) (= width 0) (= height 0) (> width ,max-w) (> (* width height) ,pic-max-const))))
         (scr-show-call (if prof
                            '(maybe-prof-phase-void 2 (maybe-prof-finish-void 3 (host-scr-show w h)))
                            '(host-scr-show w h))))
    `(progn
       (defconstant ,pic-max-const ,pic-max-val)
       (declaim (type u8 ,open-var ,screen-var)
                (type u32 ,pic-w-var ,pic-h-var ,shown-w-var ,shown-h-var)
                (type u64 ,frames-var ,@(when in-place-var (list in-place-var))))
       (defparameter ,open-var 0)
       (defparameter ,screen-var 0)
       (defparameter ,pic-w-var 0)
       (defparameter ,pic-h-var 0)
       (defparameter ,shown-w-var ,shown-w)
       (defparameter ,shown-h-var ,shown-h)
       (defparameter ,frames-var 0)
       ,@(when in-place-var
           `((defparameter ,in-place-var 0)))
       ,@(when pic-var
           `((declaim (type (simple-array u32 (,pic-max-val)) ,pic-var))
             (defvar ,pic-var (make-array ,pic-max-val :element-type 'u32 :initial-element 0))))
       ,@(when sw-zpass
           `((declaim (notinline present-sw-zpass-reset))
             (defun present-sw-zpass-reset ()
               "reset software rasterizer ZPASS occlusion query state on presenter open/close (defined in swraster.lisp)"
               nil)))
       ,@(when pair-summary
           `((declaim (notinline present-pair-summary))
             (defun present-pair-summary ()
               "the machine's pair summary, overridden by the machine when it has one"
               nil)))
       ,@(when raster-ring
           `((declaim (notinline present-ring-shows))
             (defun present-ring-shows ()
               "show the pictures that a raster ring still holds; overridden by rastring.lisp, called before any other picture"
               nil)))
       ,@(when notinline-picture
           `((declaim (notinline present-picture present-picture-put present-show present-show-black present-close))))

       (defun present-open (width height mode)
         "open the platform's screen (MODE 0 window if display, 1 window, 2 offscreen) -> 0, or negative"
         (declare (type u32 width height mode)
                  ,@(when (or screen-w screen-h) '((ignorable width height))))
         (when (= ,open-var 1)
           (return-from present-open 0))
         ,@before-open
         (let ((r (host-scr-open ,open-w ,open-h ,open-mode)))
           (declare (type s32 r))
           ,@(if screen-optional
                 `((when (and (/= r 0) (not ,screen-optional))
                     (return-from present-open r))
                   (setq ,screen-var (if (= r 0) 1 0)))
                 `((unless (= r 0)
                     (return-from present-open r))
                   (setq ,screen-var 1))))
         (setq ,open-var 1 ,frames-var 0
               ,@(when in-place-var `(,in-place-var 0))
               ,@(when (= shown-w 0) `(,shown-w-var 0 ,shown-h-var 0)))
         (setf (pr-open *present*) 1 (pr-frames *present*) 0)
         ,@(when sw-zpass '((present-sw-zpass-reset) (present-pair-reset)))
         ,@after-open
         0)

       (defun present-poll ()
         "1 once the window was asked to close"
         (if (= ,screen-var 1) (if (= (host-scr-poll) 1) 1 0) 0))

       (defun present-picture (width height)
         "begin a WIDTH x HEIGHT picture -> 1, or 0 when closed or out of bounds"
         (declare (type u32 width height))
         (if ,size-check
             0
             (progn
               ,@ring-first
               (setq ,pic-w-var width ,pic-h-var height)
               ,@(when direct '((host-scr-begin width height)))
               1)))

       ,@(if direct
             `((defun present-picture-put (i rgba)
                 "pixel I of the picture (rows packed): R in the low byte, alpha in the top"
                 (declare (type u32 i rgba))
                 (host-scr-put i (wrap 32 rgba))
                 nil)
               (defun present-picture-guest (ea)
                 "the picture's pixels from guest memory at EA, R G B A bytes, rows packed"
                 (declare (type u32 ea))
                 (host-scr-put-guest 0 ea (* ,pic-w-var ,pic-h-var))
                 nil))
             `((defmacro present-picture-put (i rgba)
                 "pixel I of the picture (rows packed): R in the low byte, alpha in the top"
                 (list 'setf (list 'aref ',pic-var i) (list 'wrap 32 rgba)))
               (defun present-picture-guest (ea)
                 "the picture's pixels from guest memory at EA, R G B A bytes, rows packed"
                 (declare (type u32 ea))
                 (dotimes (i (* ,pic-w-var ,pic-h-var))
                   (setf (aref ,pic-var i) (mem-read 32 (wrap 32 (+ ea (* 4 i))) :le)))
                 nil)))

       ,@(when in-place-var
           `((defun present-show-guest (ea width height pitch fourcc buf)
               "show display buffer BUF of guest memory in place when the window supports it -> 1, or 0"
               (declare (type u32 ea width height pitch fourcc buf))
               ,@ring-first
               (if (and (= ,open-var 1) (= ,screen-var 1) (= (host-scr-guest ea width height pitch fourcc buf) 1))
                   (progn
                     (setq ,shown-w-var width ,shown-h-var height
                           ,frames-var (+ ,frames-var 1)
                           ,in-place-var (+ ,in-place-var 1))
                     (setf (pr-frames *present*) ,frames-var)
                     (frame-shown)
                     1)
                   0))))

       ,@(unless custom-show
           `((defun ,show-fn (w h)
               (declare (type u32 w h))
               (setq ,shown-w-var w ,shown-h-var h ,frames-var (+ ,frames-var 1))
               (setf (pr-frames *present*) ,frames-var)
               (frame-shown)
               (when (= ,screen-var 1)
                 ,scr-show-call)
               ,@(when prof '((maybe-prof-present 0)))
               nil)

             (defun present-show ()
               "the picture to the screen"
               (when (= ,open-var 1)
                 ,@(cond
                     (direct
                      `(,@(when touch-overlay
                            `((maybe-touch-overlay ,pic-w-var ,pic-h-var (idx col)
                                (host-scr-put idx col))))
                        (,show-fn ,pic-w-var ,pic-h-var)))
                     (clamp-w
                      `((let ((w (min ,pic-w-var ,clamp-w)) (h (min ,pic-h-var ,clamp-h)))
                          (declare (type u32 w h))
                          (host-scr-begin w h)
                          (dotimes (y h)
                            (dotimes (x w)
                              (host-scr-put (+ (* y w) x) (aref ,pic-var (+ (* y ,pic-w-var) x)))))
                          (,show-fn w h))))
                     (t
                      `((host-scr-begin ,pic-w-var ,pic-h-var)
                        (dotimes (i (* ,pic-w-var ,pic-h-var))
                          (host-scr-put i (aref ,pic-var i)))
                        ,@(when touch-overlay
                            `((maybe-touch-overlay ,pic-w-var ,pic-h-var (idx col)
                                (host-scr-put idx col))))
                        (,show-fn ,pic-w-var ,pic-h-var)))))
               nil)

             (defun present-show-black ()
               "a black picture of the size shown last (a display turned off)"
               (when (= ,open-var 1)
                 ,@ring-first
                 (let ((w (if (= ,shown-w-var 0) 640 ,shown-w-var))
                       (h (if (= ,shown-h-var 0) 480 ,shown-h-var)))
                   (declare (type u32 w h))
                   (host-scr-begin w h)
                   (dotimes (i (* w h))
                     (host-scr-put i #xFF000000))
                   (,show-fn w h)))
               nil)))

       (defun present-shot (path)
         "the last picture shown as a PPM file at PATH -> 0, or negative"
         (declare (type string path))
         (cond ((= ,open-var 0) -1)
               ((= ,screen-var 0) -2)
               (t
                ,@ring-first
                ,@before-shot
                (if (= (host-scr-dump path) 0) 0 -2))))

       (defun present-close ()
         "close the presenter and the platform's screen"
         (when (= ,open-var 1)
           ,@before-close
           ,@(when sw-zpass '((present-sw-zpass-reset) (present-pair-reset)))
           ,@(when pair-summary '((present-pair-summary)))
           ,@close-device
           (when (= ,screen-var 1) (host-scr-close))
           (setq ,open-var 0 ,screen-var 0)
           (setf (pr-open *present*) 0))
         nil))))
