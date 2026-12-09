;;;; android.lisp - the unix resolute's threads and waits on Android (bionic) as commands: a helper thread's hand-off, the deadline wait.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. tests/hostisa/platprobe.c on the POCO F8 Pro (Snapdragon 8 Elite, Android 15), 2026-12-09, ns;
;;;; the Poco M3 (Snapdragon 662) measured 39010 (p99 397292), 521094 late (p99 804271) and 7952.

(in-package :isel)

(defhostisa android :row ("XSPE_PLATFORM" "android"))

(defhostcmd android helper-handoff
  :kind :issue :cost (:cpu 12656 :p99 213593))  ; pthread_cond_signal to the other thread's wake

(defhostcmd android mux-wait
  :kind :wait :on :kernel
  :late 66354 :p99 446197)                       ; ppoll on the fds with a deadline: its lateness

(defhostcmd android kernel-wait
  :kind :wait :on :kernel
  :cost (:cpu 2997))                             ; a sleep's and its wake's CPU on the waiting thread
