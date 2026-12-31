;;;; mscrnone.lisp - no-op menu shared-screen stubs for targets without menuscr (PS3 LV2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :gui.xmb)

(defun mscr-start (ui) (declare (type xmb ui) (ignore ui)) 0)
(defun mscr-poll (ui) (declare (type xmb ui) (ignore ui)) 0)
(defun mscr-showing-p () 0)
(defun mscr-sync-behind () nil)
(defun mscr-frame (ui) (declare (type xmb ui) (ignore ui)) 1)
(defun mscr-quit () nil)
