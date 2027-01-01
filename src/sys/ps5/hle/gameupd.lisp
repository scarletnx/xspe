;;;; gameupd.lisp - libSceGameUpdate: the check for a newer version of the game, offline: none.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The console is offline (no PSN sign-in): a check finds no update of
;;;; the game and none of its additional content. The structures, checks
;;;; and error codes are KytyPS5's src/libs/libGameUpdate.cpp [KYTYPS5]
;;;; and AnyPS5's core/libs/prx/libSceGameUpdate [ANYPS5]:
;;;;
;;;;   CheckParam  {u64 size 48, u32 option #x8, u32 reserved[9]}
;;;;   CheckResult {u64 size 48, u8 found #x8, u8 addcont found #x9, 2 pad,
;;;;                char content version[11] #xC, pad, u32 reserved[6] #x18}
;;;;   AddcontVersionInfo {u64 size 48, u8 found #x8, char content version[11] #x9, u32 reserved[6] #x14}
;;;;
;;;; Errors: NOT_INITIALIZED #x80412801, INVALID_ARGUMENT #x80412803,
;;;; INVALID_SIZE #x80412804, REQUEST_NOT_FOUND #x80412805, TOO_MANY_REQUESTS
;;;; #x80412806. Requests: 8 at once, ids #x20000000.. #x2FFFFFFF
;;;; ([ANYPS5]). A second Initialize answers 0 ([KYTYPS5]; [ANYPS5] answers
;;;; ALREADY_INITIALIZED #x80412802); sizes are checked as at least the
;;;; structure's ([KYTYPS5]; [ANYPS5] wants them exact).

(in-package :sys.ps5)

(defconstant +gu-error-not-initialized+ #x80412801)
(defconstant +gu-error-invalid-argument+ #x80412803)
(defconstant +gu-error-invalid-size+ #x80412804)
(defconstant +gu-error-request-not-found+ #x80412805)
(defconstant +gu-error-too-many-requests+ #x80412806)
(declaim (type (simple-array u32 (8)) *gu-req*) (type u32 *gu-next* *gu-init*))
(defparameter *gu-req* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *gu-next* #x20000000)
(defparameter *gu-init* 0)

(defun gu-find (id)
  "request ID's slot -> 0..7, 8 when there is none"
  (declare (type u64 id))
  (let ((s 8)) (dotimes (i 8) (when (and (= s 8) (/= id 0) (= (aref *gu-req* i) id)) (setq s i))) s))
(defun gu-request (id)
  "request ID's slot, or the error (as a value of #x80000000 or more)"
  (declare (type u64 id))
  (cond ((or (= id 0) (>= id #x80000000)) +gu-error-request-not-found+)
        ((= *gu-init* 0) +gu-error-not-initialized+)
        ((= (gu-find id) 8) +gu-error-request-not-found+)
        (t (gu-find id))))

(defhle "libSceGameUpdate" "sceGameUpdateInitialize" :ret :i32 :args () (setq *gu-init* 1) 0)
(defhle "libSceGameUpdate" "sceGameUpdateTerminate" :ret :i32 :args ()
  (if (= *gu-init* 1)
      (progn (setq *gu-init* 0) (dotimes (i 8) (setf (aref *gu-req* i) 0)) 0)
      +gu-error-not-initialized+))

;; () -> the request's id, or the error
(defhle "libSceGameUpdate" "sceGameUpdateCreateRequest" :ret :i32 :args ()
  (let ((s (gu-find 0)))
    (dotimes (i 8) (when (and (= s 8) (= (aref *gu-req* i) 0)) (setq s i)))
    (cond ((= *gu-init* 0) +gu-error-not-initialized+)
          ((= s 8) +gu-error-too-many-requests+)
          (t (let ((id *gu-next*))
               (loop while (/= (gu-find id) 8) do (setq id (if (= id #x2FFFFFFF) #x20000000 (1+ id))))
               (setq *gu-next* (if (= id #x2FFFFFFF) #x20000000 (1+ id)))
               (setf (aref *gu-req* s) id)
               id)))))

(defhle "libSceGameUpdate" "sceGameUpdateDeleteRequest" :ret :i32 :args ((id :i32))
  (let ((s (gu-request (wrap 32 id))))
    (if (>= s #x80000000) s (progn (setf (aref *gu-req* s) 0) 0))))

;; (request param *result): no update found
;; a check ends before it returns: there is nothing to abort ([ANYPS5] Export.cpp marks the request aborted)
(defhle "libSceGameUpdate" "sceGameUpdateAbortRequest" :ret :i32 :args ((id :i32))
  (let ((s (gu-request (wrap 32 id))))
    (if (>= s #x80000000) s 0)))
(defhle "libSceGameUpdate" "sceGameUpdateCheck" :ret :i32 :args ((id :i32) (param :addr) (result :addr))
  (let ((s (gu-request (wrap 32 id))))
    (cond ((>= s #x80000000) s)
          ((or (= param 0) (= result 0)) +gu-error-invalid-argument+)
          ((or (< (mem-read 64 param :le) 48) (< (mem-read 64 result :le) 48)) +gu-error-invalid-size+)
          (t (dotimes (k 5) (mem-write 64 (+ result 8 (* 8 k)) 0 :le)) 0))))

;; (service label, entitlement label, *info): no newer additional content
(defhle "libSceGameUpdate" "sceGameUpdateGetAddcontLatestVersion" :ret :i32 :args ((label :u32) (ent :addr) (info :addr))
  (cond ((or (= info 0) (= ent 0)) +gu-error-invalid-argument+)
        ((= *gu-init* 0) +gu-error-not-initialized+)
        ((< (mem-read 64 info :le) 48) +gu-error-invalid-size+)
        (t (dotimes (k 5) (mem-write 64 (+ info 8 (* 8 k)) 0 :le)) 0)))
