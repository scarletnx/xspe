;;;; android.lisp - the android platform's threads and waits as commands: the unix resolute's, which an Android build runs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. An Android build's runtime is the unix resolute (tools/ctil/resolute/unix): its helper
;;;; thread's hand-off and its deadline wait are unix.lisp's, which this table extends, with nothing of its own.
;;;; unix.lisp's prices are a FreeBSD PC's, until a device's are measured.

(in-package :isel)

(defhostisa android
  :extends unix
  :row ("XSPE_PLATFORM" "android"))
