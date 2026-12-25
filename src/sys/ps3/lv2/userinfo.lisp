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

(declaim (type (unsigned-byte 8) *userinfo-overlay* *screenshot-enabled* *ap-active* *userinfo-said*)
         (type (unsigned-byte 32) *userinfo-cb-buf*))
(defparameter *userinfo-overlay* 0)
(defparameter *screenshot-enabled* 0)
(defparameter *ap-active* 0)
(defparameter *userinfo-said* 0)
(defparameter *userinfo-cb-buf* 0)

(defun userinfo-reset ()
  (setq *userinfo-overlay* 0 *screenshot-enabled* 0 *ap-active* 0
        *userinfo-said* 0 *userinfo-cb-buf* 0)
  nil)

(defun userinfo-write-stat (stat)
  (declare (type (unsigned-byte 32) stat))
  (guest-fill stat (guest-sizeof cell-userinfo-user-stat) 0)
  (guest-set cell-userinfo-user-stat id stat userinfo-default-id)
  (guest-write-literal (+ stat (guest-offset cell-userinfo-user-stat name)) "User")
  nil)

(defun userinfo-invoke-select (cpu thunk func userdata)
  (declare (type ppu cpu) (type (unsigned-byte 32) thunk func userdata))
  (when (= *userinfo-cb-buf* 0) (setq *userinfo-cb-buf* (hle-alloc 80 16)))
  (let ((w *userinfo-cb-buf*))
    (declare (type (unsigned-byte 32) w))
    (if (= w 0)
        (setf (hle-gpr cpu 3) (wrap 64 (sext 32 cell_userinfo_error_internal)))
        (progn
          (guest-fill w 80 0)
          ;; w+0: CellUserInfoCBResult (s32 = 0 / CELL_USERINFO_RET_OK)
          ;; w+8: CellUserInfoUserStat (68 bytes, 8-aligned)
          (mem-write 32 w 0)
          (userinfo-write-stat (+ w 8))
          (hle-frame-push cpu)
          (hle-tail-call cpu func thunk w (+ w 8) userdata)))))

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
  (:returns void)
  (declare (ignorable container))
  (let ((thunk (hle-thunk-address (hle-index "cellUserInfo" "cellUserInfoSelectUser_SetList"))))
    (cond ((= (ppu-npc cpu) thunk)
           (hle-frame-return cpu)
           (setf (hle-gpr cpu 3) cell_ok))
          ((or (= set-list 0) (= func 0))
           (setf (hle-gpr cpu 3) (wrap 64 (sext 32 cell_userinfo_error_param))))
          (t (userinfo-invoke-select cpu thunk func userdata)))))

(defhle "cellUserInfo" "cellUserInfoSelectUser_ListType"
    ((list-type u32) (func u32) (container u32) (userdata u32))
  (:returns void)
  (declare (ignorable list-type container))
  (let ((thunk (hle-thunk-address (hle-index "cellUserInfo" "cellUserInfoSelectUser_ListType"))))
    (cond ((= (ppu-npc cpu) thunk)
           (hle-frame-return cpu)
           (setf (hle-gpr cpu 3) cell_ok))
          ((= func 0)
           (setf (hle-gpr cpu 3) (wrap 64 (sext 32 cell_userinfo_error_param))))
          (t (userinfo-invoke-select cpu thunk func userdata)))))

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
  (cond ((or (= src-dir 0) (= src-file 0)) cell_screenshot_error_param)
        (t (unless (logbitp 0 *userinfo-said*)
             (setq *userinfo-said* (logior *userinfo-said* 1))
             (lib:say 0 "lv2: cellScreenShotSetOverlayImage: screenshot overlays are not rendered (answered CELL_OK)"))
           cell_ok)))

;;; ---- cellSysutilNpEula ------------------------------------------------------------

(defhle "cellSysutilNpEula" "sceNpEulaCheckEulaStatus" ((param u32) (cb u32) (userdata u32))
  (declare (ignorable param cb userdata))
  (unless (logbitp 1 *userinfo-said*)
    (setq *userinfo-said* (logior *userinfo-said* 2))
    (lib:say 0 "lv2: sceNpEulaCheckEulaStatus: PSN EULA dialog is not modelled; callback not invoked (answered CELL_OK)"))
  cell_ok)

(defhle "cellSysutilNpEula" "sceNpEulaShowCurrentEula" ((param u32) (cb u32) (userdata u32))
  (declare (ignorable param cb userdata))
  (unless (logbitp 2 *userinfo-said*)
    (setq *userinfo-said* (logior *userinfo-said* 4))
    (lib:say 0 "lv2: sceNpEulaShowCurrentEula: PSN EULA dialog is not modelled; callback not invoked (answered CELL_OK)"))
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
