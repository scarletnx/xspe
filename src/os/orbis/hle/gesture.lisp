;;;; gesture.lisp - libSceSystemGesture: touch pad gestures, none ever recognized.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As [KYTYPS5] src/libs/libSystemService.cpp (namespace SystemGesture): the touch pad (input type 0)
;;;; opens with handle 1; recognizers are taken (a new or reset one is all 0) and find nothing: no
;;;; primitive touch event and no touch event (0 of them; one asked for by index or id is not found, the
;;;; event written as 0). Errors: INVALID_ARGUMENT #x80890001, EVENT_DATA_NOT_FOUND #x80890005,
;;;; INVALID_HANDLE #x80890006. Sizes: SceSystemGesturePrimitiveTouchEvent 80 bytes,
;;;; SceSystemGestureTouchRecognizer 2888, SceSystemGestureTouchRecognizerInformation 296,
;;;; SceSystemGestureTouchEvent 168.

(in-package :os.orbis)

(defconstant +sgst-error-invalid-argument+ #x80890001)
(defconstant +sgst-error-not-initialized+ #x80890002)
(defconstant +sgst-error-already-initialized+ #x80890003)
(defconstant +sgst-error-event-data-not-found+ #x80890005)
(defconstant +sgst-error-invalid-handle+ #x80890006)
(defconstant +sgst-handles+ 4)

(declaim (type (simple-array u8 (5)) *sgst-open*)
         (type u32 *sgst-prim-init* *sgst-area-w* *sgst-area-h*))
(defparameter *sgst-open* (make-array 5 :element-type 'u8 :initial-element 0))
(defparameter *sgst-prim-init* 0)
(defparameter *sgst-area-w* 1920)
(defparameter *sgst-area-h* 943)

(defun sgst-handle-p (h)
  (declare (type u64 h))
  (let ((x (wrap 32 h)))
    (and (>= x 1) (<= x +sgst-handles+) (or (= x 1) (/= (aref *sgst-open* x) 0)))))

(defun sgst-call (handle ptr)
  "the checks of a call on a recognizer: the handle, then PTR not null -> 0 or the error ([FPPS4])"
  (declare (type u64 handle ptr))
  (cond ((not (sgst-handle-p handle)) +sgst-error-invalid-handle+)
        ((= ptr 0) +sgst-error-invalid-argument+)
        (t 0)))
(defun sgst-none (handle recognizer event size)
  "an event looked for and not found: EVENT (SIZE bytes) written as 0"
  (declare (type u64 handle recognizer event size))
  (let ((e (sgst-call handle recognizer)))
    (declare (type u64 e))
    (cond ((/= e 0) e)
          (t (when (/= event 0) (guest-zero (wrap 32 event) size)) +sgst-error-event-data-not-found+))))
(defun sgst-events (handle recognizer buffer capacity count size)
  "the events of a call: 0 of them, the first slot of BUFFER written as 0"
  (declare (type u64 handle recognizer buffer capacity count size))
  (let ((e (sgst-call handle (if (= recognizer 0) 0 count))))
    (declare (type u64 e))
    (when (= e 0)
      (mem-write 32 count 0 :le)
      (when (and (/= buffer 0) (/= capacity 0)) (guest-zero (wrap 32 buffer) size)))
    e))

(defhle "libSceSystemGesture" "sceSystemGestureOpen" :ret :i32 :args ((input :i32) (param :addr))
  (if (/= (wrap 32 input) 0)
      +sgst-error-invalid-argument+
      (let ((h 0))
        (dotimes (k +sgst-handles+)
          (when (and (= h 0) (= (aref *sgst-open* (+ k 1)) 0)) (setq h (+ k 1))))
        (when (= h 0) (setq h 1))
        (setf (aref *sgst-open* h) 1)
        h)))
(defhle "libSceSystemGesture" "sceSystemGestureClose" :ret :i32 :args ((handle :i32))
  (let ((h (wrap 32 handle)))
    (if (not (sgst-handle-p h))
        +sgst-error-invalid-handle+
        (progn (setf (aref *sgst-open* h) 0) 0))))
(defhle "libSceSystemGesture" "sceSystemGestureInitializePrimitiveTouchRecognizer" :ret :i32 :args ()
  (setq *sgst-prim-init* 1) 0)
(defhle "libSceSystemGesture" "sceSystemGestureFinalizePrimitiveTouchRecognizer" :ret :i32 :args ()
  (setq *sgst-prim-init* 0) 0)
(defhle "libSceSystemGesture" "sceSystemGestureResetPrimitiveTouchRecognizer" :ret :i32 :args ((handle :i32))
  (if (not (sgst-handle-p handle)) +sgst-error-invalid-handle+ 0))
(defhle "libSceSystemGesture" "sceSystemGestureUpdatePrimitiveTouchRecognizer" :ret :i32
  :args ((handle :i32) (input :addr))
  (if (not (sgst-handle-p handle)) +sgst-error-invalid-handle+ 0))
(defhle "libSceSystemGesture" "sceSystemGestureGetPrimitiveTouchEvents" :ret :i32
  :args ((handle :i32) (buffer :addr) (capacity :u32) (count :addr))
  (sgst-events handle 1 buffer capacity count 80))
(defhle "libSceSystemGesture" "sceSystemGestureGetPrimitiveTouchEventsCount" :ret :i32 :args ((handle :i32))
  (if (not (sgst-handle-p handle)) +sgst-error-invalid-handle+ 0))
(defhle "libSceSystemGesture" "sceSystemGestureGetPrimitiveTouchEventByIndex" :ret :i32
  :args ((handle :i32) (index :u32) (event :addr))
  (sgst-none handle 1 event 80))
(defhle "libSceSystemGesture" "sceSystemGestureGetPrimitiveTouchEventByPrimitiveID" :ret :i32
  :args ((handle :i32) (id :u16) (event :addr))
  (sgst-none handle 1 event 80))

;; recognizer state kept in its 2888-byte block: +0 type u32, +4 handle u32, +8 rect (x,y,w,h: 4x s16) ([FPPS4])
(defun sgst-write-rect (dst rect)
  (declare (type u64 dst rect))
  (if (= rect 0)
      (progn (mem-write 16 dst 0 :le) (mem-write 16 (+ dst 2) 0 :le)
             (mem-write 16 (+ dst 4) *sgst-area-w* :le) (mem-write 16 (+ dst 6) *sgst-area-h* :le))
      (mem-write 64 dst (mem-read 64 rect :le) :le))
  nil)

(defhle "libSceSystemGesture" "sceSystemGestureCreateTouchRecognizer" :ret :i32
  :args ((handle :i32) (recognizer :addr) (type :i32) (rectangle :addr) (param :addr))
  (let ((e (sgst-call handle recognizer)))
    (declare (type u64 e))
    (when (= e 0)
      (guest-zero (wrap 32 recognizer) 2888)
      (mem-write 32 recognizer (wrap 32 type) :le)
      (mem-write 32 (+ recognizer 4) (wrap 32 handle) :le)
      (sgst-write-rect (+ recognizer 8) rectangle))
    e))
(defhle "libSceSystemGesture" "sceSystemGestureAppendTouchRecognizer" :ret :i32
  :args ((handle :i32) (recognizer :addr))
  (sgst-call handle recognizer))
(defhle "libSceSystemGesture" "sceSystemGestureRemoveTouchRecognizer" :ret :i32
  :args ((handle :i32) (recognizer :addr))
  (sgst-call handle recognizer))
(defhle "libSceSystemGesture" "sceSystemGestureResetTouchRecognizer" :ret :i32
  :args ((handle :i32) (recognizer :addr))
  (let ((e (sgst-call handle recognizer)))
    (declare (type u64 e))
    (when (= e 0)
      (let ((ty (mem-read 32 recognizer :le)) (r64 (mem-read 64 (+ recognizer 8) :le)))
        (guest-zero (wrap 32 recognizer) 2888)
        (mem-write 32 recognizer ty :le)
        (mem-write 32 (+ recognizer 4) (wrap 32 handle) :le)
        (mem-write 64 (+ recognizer 8) r64 :le)))
    e))
(defhle "libSceSystemGesture" "sceSystemGestureGetTouchRecognizerInformation" :ret :i32
  :args ((handle :i32) (recognizer :addr) (info :addr))
  (let ((e (sgst-call handle (if (= recognizer 0) 0 info))))
    (declare (type u64 e))
    (when (= e 0)
      (guest-zero (wrap 32 info) 296)
      (mem-write 32 info (mem-read 32 recognizer :le) :le)
      (mem-write 32 (+ info 4) (wrap 32 handle) :le)
      (mem-write 64 (+ info 8) (mem-read 64 (+ recognizer 8) :le) :le))
    e))
(defhle "libSceSystemGesture" "sceSystemGestureUpdateTouchRecognizer" :ret :i32
  :args ((handle :i32) (recognizer :addr))
  (sgst-call handle recognizer))
(defhle "libSceSystemGesture" "sceSystemGestureUpdateAllTouchRecognizer" :ret :i32 :args ((handle :i32))
  (if (not (sgst-handle-p handle)) +sgst-error-invalid-handle+ 0))
(defhle "libSceSystemGesture" "sceSystemGestureUpdateTouchRecognizerRectangle" :ret :i32
  :args ((handle :i32) (recognizer :addr) (rectangle :addr))
  (let ((e (sgst-call handle (if (= recognizer 0) 0 rectangle))))
    (when (= e 0) (sgst-write-rect (+ recognizer 8) rectangle))
    e))
(defhle "libSceSystemGesture" "sceSystemGestureGetTouchEvents" :ret :i32
  :args ((handle :i32) (recognizer :addr) (buffer :addr) (capacity :u32) (count :addr))
  (sgst-events handle recognizer buffer capacity count 168))
(defhle "libSceSystemGesture" "sceSystemGestureGetTouchEventsCount" :ret :i32
  :args ((handle :i32) (recognizer :addr))
  (sgst-call handle recognizer))
(defhle "libSceSystemGesture" "sceSystemGestureGetTouchEventByIndex" :ret :i32
  :args ((handle :i32) (recognizer :addr) (index :u32) (event :addr))
  (sgst-none handle recognizer event 168))
(defhle "libSceSystemGesture" "sceSystemGestureGetTouchEventByEventID" :ret :i32
  :args ((handle :i32) (recognizer :addr) (id :u32) (event :addr))
  (sgst-none handle recognizer event 168))
;; [ANYPS5] libSceSystemGesture/Export.cpp: the version #x6A00; record touch area dimensions ([FPPS4])
(defhle "libSceSystemGesture" "sceSystemGestureDebugGetVersion" :ret :i32 :args () #x6A00)
(defhle "libSceSystemGesture" "sceSystemGestureSetTouchAreaInformation" :ret :i32
  :args ((handle :i32) (info :addr))
  (cond ((= info 0) +sgst-error-invalid-argument+)
        ((not (sgst-handle-p handle)) +sgst-error-invalid-handle+)
        (t (let ((w (mem-read 16 (+ info 4) :le)) (h (mem-read 16 (+ info 6) :le)))
             (when (> w 0) (setq *sgst-area-w* w))
             (when (> h 0) (setq *sgst-area-h* h)))
           0)))
