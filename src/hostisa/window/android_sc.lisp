;;;; android_sc.lisp - the Android window back end android_sc (tools/ctil/resolute/window/winand.c): ASurfaceTransaction and AChoreographer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. The NDK's surface control (API 29+): ASurfaceTransaction_setBuffer with the frame's acquire
;;;; fence, ASurfaceTransaction_setDesiredPresentTime (the vblank the schedule aims at, CLOCK_MONOTONIC ns),
;;;; ASurfaceTransaction_apply (issues); its OnComplete callback the present's stamp (ASurfaceTransactionStats_
;;;; getLatchTime / getPresentFenceFd), the release fence the buffer back. AChoreographer_postVsyncCallback (API 33,
;;;; its frame time and the next vsyncs' expected times) the vblank's source, on a looper whose fd joins the deadline
;;;; wait (ALooper_addFd / ALooper_pollOnce with the deadline). winand.c does the show as one call (win_scanout_show:
;;;; setBuffer, setDesiredPresentTime, apply, then the wait for the transaction before's OnComplete); on two phones
;;;; that call took a vsync, median 16.5 ms on the F8 and 15.7 ms on the M3 (tests/isa/adreno/presentwin.lisp, UBWC,
;;;; 2026-12-09): the wait, not the calls, which are not timed apart yet.

(in-package :isel)

(defhostisa android-surface
  :row ("XSPE_WINDOW_HOST" "android_sc")
  :clock :monotonic
  :presents t
  :shows-picture t
  :resources ((surface :surface) (buffer :slots 3))
  :sources ((vsync :kind :periodic :fd t :latch-real 1000000 :latch-real-verified nil))
  :scanout (:source vsync :complete transaction-complete :poll looper-poll
            :issue (set-buffer set-desired-present-time apply)))

(defhostcmd android-surface set-buffer :kind :issue :operands ((buffer :slot) (acquire-fence :fd)) :writes (surface)
  :holds (buffer :until released))
(defhostcmd android-surface set-desired-present-time :kind :issue :operands ((at :u64)) :writes (surface))
(defhostcmd android-surface apply :kind :issue :writes (surface) :gives shown)
(defhostcmd android-surface transaction-complete :kind :wait :takes shown :on :vblank :fd t)
(defhostcmd android-surface looper-poll :kind :poll :takes shown :fd t)
(defhostcmd android-surface choreographer-vsync :kind :wait :on :vblank :fd t)
