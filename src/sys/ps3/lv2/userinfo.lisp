;;;; userinfo.lisp - cellUserInfo, cellScreenShotUtility, cellSysutilNpEula and cellSysutilAp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Local user profile (single user id 1, "User", matching /dev_hdd0/home/00000001
;;;; in savedata.lisp), system screenshot toggle, PSN EULA status and AP mode
;;;; utility ([RPCS3] Modules/cellUserInfo.cpp, cellScreenshot.cpp,
;;;; cellSysutilNpEula.cpp, cellSysutilAp.cpp, [CHONKYPS3], facts only).

(in-package :sys.ps3.lv2)

(defconstant cell_userinfo_error_busy #x8002C301)
(defconstant cell_userinfo_error_internal #x8002C302)
(defconstant cell_userinfo_error_param #x8002C303)
(defconstant cell_userinfo_error_no_user #x8002C304)

(defconstant cell_screenshot_error_internal #x8002D101)
(defconstant cell_screenshot_error_param #x8002D102)
(defconstant cell_screenshot_error_deactivated #x8002D103)

(defconstant cell_sysutil_ap_error_param #x8002CD01)

(defconstant userinfo-default-id 1)

(define-guest-struct cell-userinfo-user-stat
  (id u32) (name u8 64))

(define-guest-struct cell-userinfo-user-list
  (user-id u32 16))

(declaim (type (unsigned-byte 8) *userinfo-overlay* *screenshot-enabled* *ap-active* *userinfo-said*
               *userinfo-cb-due*)
         (type (unsigned-byte 32) *userinfo-cb-buf* *userinfo-cb-func* *userinfo-cb-data*))
(defparameter *userinfo-overlay* 0)
(defparameter *screenshot-enabled* 0)
(defparameter *ap-active* 0)
(defparameter *userinfo-said* 0)
(defparameter *userinfo-cb-due* 0)
(defparameter *userinfo-cb-buf* 0)
(defparameter *userinfo-cb-func* 0)
(defparameter *userinfo-cb-data* 0)

(defun userinfo-reset ()
  (setq *userinfo-overlay* 0 *screenshot-enabled* 0 *ap-active* 0
        *userinfo-said* 0 *userinfo-cb-due* 0 *userinfo-cb-buf* 0
        *userinfo-cb-func* 0 *userinfo-cb-data* 0)
  nil)

(defun userinfo-write-stat (stat)
  (declare (type (unsigned-byte 32) stat))
  (guest-fill stat (guest-sizeof cell-userinfo-user-stat) 0)
  (guest-set cell-userinfo-user-stat id stat userinfo-default-id)
  (guest-write-literal (+ stat (guest-offset cell-userinfo-user-stat name)) "User")
  nil)

(defun userinfo-queue-select (func userdata)
  "queue the user-selection callback FUNC(CELL_USERINFO_RET_OK, stat*, userdata) for delivery
   from cellSysutilCheckCallback -> CELL_OK or an error ([RPCS3] Modules/cellUserInfo.cpp, facts only)"
  (declare (type (unsigned-byte 32) func userdata))
  (when (/= *userinfo-cb-due* 0) (return-from userinfo-queue-select cell_userinfo_error_busy))
  (when (= *userinfo-cb-buf* 0) (setq *userinfo-cb-buf* (hle-alloc 80 16)))
  (if (= *userinfo-cb-buf* 0)
      cell_userinfo_error_internal
      (progn
        (userinfo-write-stat *userinfo-cb-buf*)
        (setq *userinfo-cb-func* func *userinfo-cb-data* userdata *userinfo-cb-due* 1)
        cell_ok)))

(defun userinfo-deliver (cpu)
  "from cellSysutilCheckCallback: deliver a queued cellUserInfoSelectUser_* callback,
   passing CELL_USERINFO_RET_OK (0) in r3, the 68-byte CellUserInfoUserStat* in r4, and
   userdata in r5 -> T when called"
  (declare (type ppu cpu))
  (if (= *userinfo-cb-due* 0)
      nil
      (progn
        (setq *userinfo-cb-due* 0)
        (hle-tail-call cpu *userinfo-cb-func*
                       (hle-thunk-address (hle-index "cellSysutil" "cellSysutilCheckCallback"))
                       0 *userinfo-cb-buf* *userinfo-cb-data*)
        t)))

;;; ---- cellUserInfo -----------------------------------------------------------------

(defhle "cellUserInfo" "cellUserInfoGetStat" ((id u32) (stat u32))
  (cond ((= stat 0) cell_userinfo_error_param)
        ((and (/= id 0) (/= id userinfo-default-id)) cell_userinfo_error_no_user)
        (t (userinfo-write-stat stat)
           cell_ok)))

(defhle "cellUserInfo" "cellUserInfoGetList" ((list-num u32) (list-buf u32) (current-user-id u32))
  (cond ((and (= list-num 0) (= list-buf 0) (= current-user-id 0)) cell_userinfo_error_param)
        (t (when (/= list-num 0) (mem-write 32 list-num 1))
           (when (/= list-buf 0)
             (guest-fill list-buf (guest-sizeof cell-userinfo-user-list) 0)
             (mem-write 32 list-buf userinfo-default-id))
           (when (/= current-user-id 0) (mem-write 32 current-user-id userinfo-default-id))
           cell_ok)))

(defhle "cellUserInfo" "cellUserInfoEnableOverlay" ((enable s32))
  (setq *userinfo-overlay* (if (/= enable 0) 1 0))
  cell_ok)

(defhle "cellUserInfo" "cellUserInfoSelectUser_SetList"
    ((set-list u32) (func u32) (container u32) (userdata u32))
  (declare (ignorable container))
  (if (or (= set-list 0) (= func 0))
      cell_userinfo_error_param
      (userinfo-queue-select func userdata)))

(defhle "cellUserInfo" "cellUserInfoSelectUser_ListType"
    ((list-type u32) (func u32) (container u32) (userdata u32))
  (declare (ignorable list-type container))
  (if (= func 0)
      cell_userinfo_error_param
      (userinfo-queue-select func userdata)))

;;; ---- cellScreenShotUtility --------------------------------------------------------

(defhle "cellScreenShotUtility" "cellScreenShotEnable" ()
  (setq *screenshot-enabled* 1)
  cell_ok)

(defhle "cellScreenShotUtility" "cellScreenShotDisable" ()
  (setq *screenshot-enabled* 0)
  cell_ok)

(defhle "cellScreenShotUtility" "cellScreenShotSetParameter" ((param u32))
  (cond ((= param 0) cell_screenshot_error_param)
        (t (unless (logbitp 3 *userinfo-said*)
             (setq *userinfo-said* (logior *userinfo-said* 8))
             (lib:say 0 "lv2: cellScreenShotSetParameter: screenshot metadata is not persisted (answered CELL_OK)"))
           cell_ok)))

(defhle "cellScreenShotUtility" "cellScreenShotSetOverlayImage"
    ((src-dir u32) (src-file u32) (offset-x s32) (offset-y s32))
  (declare (ignorable offset-x offset-y))
  (cond ((or (= src-dir 0) (= src-file 0)) cell_screenshot_error_param)
        (t (unless (logbitp 0 *userinfo-said*)
             (setq *userinfo-said* (logior *userinfo-said* 1))
             (lib:say 0 "lv2: cellScreenShotSetOverlayImage: screenshot overlays are not rendered (answered CELL_OK)"))
           cell_ok)))

;;; ---- cellSysutilNpEula ------------------------------------------------------------
;; Async EULA dialogs take a completion callback that is not modelled here; keep
;; them as DEFHLE-TODO so callers are not hung waiting for an uninvoked callback.
(defhle-todo "cellSysutilNpEula"
  "sceNpEulaCheckEulaStatus" "sceNpEulaShowCurrentEula")

(defhle "cellSysutilNpEula" "sceNpEulaAbort" ()
  (unless (logbitp 4 *userinfo-said*)
    (setq *userinfo-said* (logior *userinfo-said* 16))
    (lib:say 0 "lv2: sceNpEulaAbort: PSN EULA dialog is not active (answered CELL_OK)"))
  cell_ok)

;;; ---- cellSysutilAp ----------------------------------------------------------------

(defhle "cellSysutilAp" "cellSysutilApGetRequiredMemSize" ()
  (:returns u32)
  #x100000)

(defhle "cellSysutilAp" "cellSysutilApOn" ((param u32) (container u32))
  (declare (ignorable container))
  (if (= param 0) cell_sysutil_ap_error_param (progn (setq *ap-active* 1) cell_ok)))

(defhle "cellSysutilAp" "cellSysutilApOff" ()
  (setq *ap-active* 0)
  cell_ok)
