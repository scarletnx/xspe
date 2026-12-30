;;;; menu.lisp - the menu window back end (XSPE_WINDOW_HOST=menu) as a command ISA: pictures in the memory that the menu which started the kit lends.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/window.md "The menu's screen", docs/hostisa.md. window/winmenu.c on the layout of window/menuscr.h: three
;;;; slots of R G B X, one the kit's, one the menu's and one between them; a show exchanges the kit's with the one between
;;;; (one atomic exchange) and sends one packet on the socket, so neither side ever waits for the other. The menu draws the
;;;; newest slot in its own window at its own pace: no vblank comes back, the schedule paces (the :pace anchor), as with
;;;; sdl3. The menu's refresh is a word of the shared memory (win_refresh). Declared, not measured.

(in-package :isel)

(defhostisa menu-window
  :row ("XSPE_WINDOW_HOST" "menu")
  :clock :monotonic
  :shows-picture t
  :resources ((slot :slots 3) (socket :queue))
  :scanout (:poll read-words :issue swap-slot))

;; the picture drawn becomes the newest, and the slot that comes back is the kit's to draw in at once
(defhostcmd menu-window swap-slot :kind :issue :operands ((s :slot)) :reads (slot) :writes (slot socket))
;; the menu's words in place, and one recv() that finds the menu's end closed
(defhostcmd menu-window read-words :kind :poll :fd t)
