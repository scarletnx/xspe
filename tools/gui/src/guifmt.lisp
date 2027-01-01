;;;; guifmt.lisp - canonical little-endian RGBA8 texel format for the native Lisp GUI.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before the presenter back ends so every GPU host (Vulkan, Direct3D 12,
;;;; Metal 4, RSX, raw GPUs, software) includes RGBA8-UNORM in its generated format
;;;; tables without modifying searched core files.

(in-package :cl-user)

(core:deftexfmt gui-rgba8-unorm (:code #x13010 :usage (:color :texture) :props (:endian :little))
  (32 (a 8 unorm) (b 8 unorm) (g 8 unorm) (r 8 unorm)))
