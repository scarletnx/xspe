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

(declaim (type (unsigned-byte 8) *userinfo-overlay* *screenshot-enabled* *ap-active*))
(defparameter *userinfo-overlay* 0)
(defparameter *screenshot-enabled* 0)
(defparameter *ap-active* 0)

(defun userinfo-reset ()
  (setq *userinfo-overlay* 0 *screenshot-enabled* 0 *ap-active* 0)
  nil)

;;; ---- cellUserInfo -----------------------------------------------------------------
;;;; CellUserInfoUserStat (68 bytes): u32 id, char name[64]
;;;; CellUserInfoUserList (64 bytes): u32 userId[16]

(defhle "cellUserInfo" "cellUserInfoGetStat" ((id u32) (stat u32))
  (cond ((= stat 0) cell_userinfo_error_param)
        ((and (/= id 0) (/= id userinfo-default-id)) cell_userinfo_error_no_user)
        (t (guest-fill stat 68 0)
           (mem-write 32 stat userinfo-default-id)
           (guest-write-literal (+ stat 4) "User")
           cell_ok)))

(defhle "cellUserInfo" "cellUserInfoGetList" ((list-num u32) (list-buf u32) (current-user-id u32))
  (cond ((and (= list-num 0) (= list-buf 0) (= current-user-id 0)) cell_userinfo_error_param)
        (t (when (/= list-num 0) (mem-write 32 list-num 1))
           (when (/= list-buf 0)
             (guest-fill list-buf 64 0)
             (mem-write 32 list-buf userinfo-default-id))
           (when (/= current-user-id 0) (mem-write 32 current-user-id userinfo-default-id))
           cell_ok)))

(defhle "cellUserInfo" "cellUserInfoEnableOverlay" ((enable s32))
  (setq *userinfo-overlay* (if (/= enable 0) 1 0))
  cell_ok)

(defhle "cellUserInfo" "cellUserInfoSelectUser_SetList"
    ((set-list u32) (func u32) (container u32) (userdata u32))
  (:returns void)
  (declare (ignorable container))
  (if (or (= set-list 0) (= func 0))
      (setf (hle-gpr cpu 3) (wrap 64 (sext 32 cell_userinfo_error_param)))
      (let ((w (prx-scratch)))
        (mem-write 32 w 0)                     ; CELL_USERINFO_RET_OK
        (mem-write 32 (+ w 4) userinfo-default-id)
        (hle-tail-call cpu func (ppu-lr cpu) w (+ w 4) userdata))))

(defhle "cellUserInfo" "cellUserInfoSelectUser_ListType"
    ((list-type u32) (func u32) (container u32) (userdata u32))
  (:returns void)
  (declare (ignorable list-type container))
  (if (= func 0)
      (setf (hle-gpr cpu 3) (wrap 64 (sext 32 cell_userinfo_error_param)))
      (let ((w (prx-scratch)))
        (mem-write 32 w 0)
        (mem-write 32 (+ w 4) userinfo-default-id)
        (hle-tail-call cpu func (ppu-lr cpu) w (+ w 4) userdata))))

;;; ---- cellScreenShotUtility --------------------------------------------------------

(defhle "cellScreenShotUtility" "cellScreenShotEnable" ()
  (setq *screenshot-enabled* 1)
  cell_ok)

(defhle "cellScreenShotUtility" "cellScreenShotDisable" ()
  (setq *screenshot-enabled* 0)
  cell_ok)

(defhle "cellScreenShotUtility" "cellScreenShotSetParameter" ((param u32))
  (if (= param 0) cell_screenshot_error_param cell_ok))

(defhle "cellScreenShotUtility" "cellScreenShotSetOverlayImage"
    ((src-dir u32) (src-file u32) (offset-x s32) (offset-y s32))
  (declare (ignorable offset-x offset-y))
  (if (or (= src-dir 0) (= src-file 0)) cell_screenshot_error_param cell_ok))

;;; ---- cellSysutilNpEula ------------------------------------------------------------

(defhle "cellSysutilNpEula" "sceNpEulaCheckEulaStatus" ((param u32) (cb u32) (userdata u32))
  (declare (ignorable param cb userdata))
  cell_ok)

(defhle "cellSysutilNpEula" "sceNpEulaShowCurrentEula" ((param u32) (cb u32) (userdata u32))
  (declare (ignorable param cb userdata))
  cell_ok)

(defhle "cellSysutilNpEula" "sceNpEulaAbort" ()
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
