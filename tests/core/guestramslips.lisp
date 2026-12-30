;;;; guestramslips.lisp - what is no answer to where a machine has memory, a form a line (devregslips.cmake runs each).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(guest-ram)
(progn (guest-area "staging" 0 #x100000 #x200000) (guest-ram))
(progn (guest-area "staging" #x0F000000 #x100000) (guest-area "a disc" #x0FF00000 #x100001) (guest-ram))
(progn (guest-area "staging" #x0F000000 #x100000) (defvar *n* 0) (defbusmap t1 (:bits 28 :sizes (8) :open 0) (ram 0 #x100 :ram *n*)) (guest-ram))
(progn (guest-area "staging" #x0F000000 #x100000) (defbusmap t1 (:bits 32 :sizes (8) :open 0) (ram #x10000000 #x100 :ram #x10000000)) (guest-ram))
(progn (guest-area "staging" #x0F000000 #x100000) (guest-area "a cartridge" #x01000000 #x02000000 #x01900000) (host-code-room))
(progn (guest-area "staging" #x0F000000 #x100000) (build-code-room) (guest-area "late" #x01000000 #x00D00000) (kept-guest-ram))
