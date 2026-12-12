;;;; package.lisp - the SYS.XSX package: the Xbox Series X|S's loader, memory map and HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Gen9 (GDK) title is an x86-64 PE32+ executable that imports the
;;;; console's DLLs (src/sys/xsx/README.md). The CPU is the shared x86-64
;;;; area's (SYS.X64); this package has the memory map (layout.lisp), the
;;;; PE32+ loader (src/sys/x64/pe.lisp, shared), the start of the title (boot.lisp), and, in
;;;; the HLE area src/sys/xsx/hle, the console DLLs' functions.

(defpackage :sys.xsx
  (:use :cl :core :lib :isa.x86 :sys.x64)
  (:export
    ;; the build-time profile (profile.lisp; overridden by XSPE_XBOX_PROFILE for Xbox One)
    #:*xbox-form-name* #:*xbox-tag* #:+xbox-device-type+ #:+xbox-gpu-optimal+ #:+xbox-standard+ #:+xbox-esram-size+
    ;; the memory map (layout.lisp)
    #:+stack-base+ #:+stack-end+ #:+teb-base+ #:+kdata-end+ #:+hobj-base+ #:+hobj-end+
    #:+heap-base+ #:+heap-end+ #:+virt-base+ #:+virt-end+ #:+phys-base+ #:+phys-end+
    ;; the start (boot.lisp); the loader is the shared x86-64 area's (src/sys/x64/pe.lisp)
    #:xbox-say #:xsx-load-title #:xsx-start))
