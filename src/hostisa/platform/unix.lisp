;;;; unix.lisp - the unix resolute's threads and waits as commands: a helper thread's hand-off, the deadline wait.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. tests/hostisa/frameloop.c calibrate, fbsd-srv (FreeBSD 15, i5-9400), 2026-12-09, ns.

(in-package :isel)

(defhostisa unix :row ("XSPE_PLATFORM" "unix"))

(defhostcmd unix helper-handoff
  :kind :issue :cost (:cpu 2714 :p99 6351))  ; pthread_cond_signal to the other thread's wake

(defhostcmd unix mux-wait
  :kind :wait :on :kernel
  :late 135478 :p99 170325)                   ; ppoll on the fds with a deadline: its lateness

(defhostcmd unix kernel-wait
  :kind :wait :on :kernel
  :cost (:cpu 1352))                          ; a sleep's and its wake's CPU on the waiting thread
