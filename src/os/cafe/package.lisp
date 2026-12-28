;;;; package.lisp - the OS.CAFE package: Cafe OS, the Wii U's operating system, over one board's hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.cafe
  (:use :cl :core :lib :isa.ppc)
  (:export
    ;; where the call thunks and data import slots are (a board's memory map takes them from here)
    #:+hle-thunk-base+ #:+hle-thunk-size+ #:+hle-data-base+
    ;; the table of calls (svc.lisp)
    #:defsvc-decl #:*svc-decls* #:svc-decl #:svc-decl-by-name #:svc-arg
    #:+cafe-exit+ #:+cafe-os-get-core-id+ #:+cafe-os-get-core-count+ #:+cafe-os-get-time+ #:+cafe-os-get-tick+
    #:+cafe-os-report+ #:+cafe-os-alloc+ #:+cafe-os-screen-init+ #:+cafe-os-screen-get-buf-size+
    #:+cafe-os-screen-set-buf+ #:+cafe-os-screen-enable+ #:+cafe-os-screen-clear+ #:+cafe-os-screen-put-pixel+
    #:+cafe-os-screen-flip+ #:+cafe-gx2-init+ #:+cafe-gx2-shutdown+ #:+cafe-gx2-set-tv-buf+
    #:+cafe-gx2-set-drc-buf+ #:+cafe-gx2-set-tv-enable+ #:+cafe-gx2-set-drc-enable+ #:+cafe-gx2-copy-color+
    #:+cafe-gx2-swap+ #:+cafe-gx2-flush+ #:+cafe-gx2-wait-vsync+ #:+cafe-gx2-get-swap-status+
    #:+cafe-vpad-init+ #:+cafe-vpad-read+ #:+cafe-procui-init+ #:+cafe-procui-process+
    #:+cafe-procui-shutdown+ #:+cafe-os-free+ #:+cafe-unknown-stub+
    ;; what a board defines (hle.lisp)
    #:cafe-hw-read8 #:cafe-hw-read32 #:cafe-hw-write32 #:cafe-hw-backing #:cafe-hw-exit #:cafe-hw-fb
    #:cafe-hw-fb-width #:cafe-hw-fb-height #:cafe-hw-fb-stride #:cafe-hw-set-fb #:cafe-hw-set-screen-buffer
    #:cafe-hw-set-tv-size #:cafe-hw-set-tv-format #:cafe-hw-set-enable #:cafe-hw-flip #:cafe-hw-vsync
    #:cafe-hw-swap-count #:cafe-hw-flip-count #:cafe-hw-vbl-count #:cafe-hw-pad-hold
    ;; what a board calls (hle.lisp)
    #:cafe-reset #:cafe-register-import #:cafe-register-data-import #:cafe-lookup-import
    #:cafe-thunk-addr #:cafe-dispatch
    #:*cafe-calls* #:*os-report-len* #:*os-report-buf* #:*heap-ptr*))

(in-package :os.cafe)

;; Cafe OS system RPL HLE area (64 KiB, clear of RPX .text at 02000000h..07FFFFFFh and MMIO):
;; lower 32 KiB holds 8-byte (sc; blr) function thunks; upper 32 KiB holds .dimport_* data slots.
(defconstant +hle-thunk-base+ #x0F000000)
(defconstant +hle-thunk-size+ #x00010000)
(defconstant +hle-data-base+  (+ +hle-thunk-base+ #x8000))
