;;;; menu.lisp - the input host XSPE_INPUT_HOST=menu (tools/ctil/resolute/hid/hidmenu.c): the devices of the menu that shows the kit's picture, in shared memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, "Input back ends". The pump's calls as commands; :delivers what reaches the guest side
;;;; (hidsolve, src/lib/hidpath.lisp: (device :form :stream|:events|:sample :encoding :by CALL :cost (:ops N)));
;;;; :thread (:forced WAY) where the platform runs it. Costs marked estimate are not measured.

(in-package :isel)

;; The menu's own thread writes the pads and the keys as its window system reports them; the guest's sample reads them in
;; place, so the only call is the window's (its socket's one recv).
(defhostisa input-menu :row ("XSPE_INPUT_HOST" "menu") :pump hidb-pump :events 2
  :delivers ((keyboard :form :events :encoding :usage :by read-ring :cost (:ops 4))
             (pointer :form :events :encoding :abstract :by read-ring :cost (:ops 6))
             (pad :form :sample :encoding :abstract :by read-pads :cost (:ops 8))))

(defhostcmd input-menu read-pads :kind :poll :cost (:cpu 40 :p99 200))            ; estimate: words of shared memory
(defhostcmd input-menu read-ring :kind :poll :cost (:cpu 60 :p99 300))            ; estimate: a count, then its events
(defhostcmd input-menu hidb-pump :kind :poll :fd t :cost (:cpu 800 :p99 3000)     ; estimate: one recv() of the socket
  :splits ((read-pads) (read-ring)))
