;;;; menu.lisp - the sound device of the menu that shows the kit's picture (XSPE_AUDIO_HOST=menu) as a command ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/ctil/resolute/unix/menuaud.c: a period ring in the memory that the menu lends (window/menuscr.h), stored into by
;;;; the mixer (PCM_STORE, pcmput.h), taken from by the menu's own device thread. Costs marked estimate are not measured.

(in-package :isel)

(defhostisa audio-menu
  :row ("XSPE_AUDIO_HOST" "menu")
  :clock :monotonic
  :resources ((ring :slots 2))
  :sources ((period :kind :periodic)))

(defhostcmd audio-menu ring-begin
  :reads (ring) :writes (ring)
  :kind :issue
  :cost (:cpu 100 :p99 400))    ; estimate: the menu's words of shared memory

(defhostcmd audio-menu ring-commit
  :reads (ring) :writes (ring)
  :kind :issue
  :gives (period-done :source period)
  :holds (ring :until period-done)
  :cost (:cpu 50 :p99 300))     ; estimate: a release store of the count given

(defhostcmd audio-menu ring-taken
  :reads (ring)
  :kind :poll
  :takes period-done
  :cost (:cpu 60 :p99 300))     ; estimate: an acquire load of the count taken, and the clock

(defhostcmd audio-menu wait-sleep
  :takes period-done
  :kind :wait :on :period
  :cost (:cpu 1500 :p99 60000)) ; estimate: nanosleep of a period at most
