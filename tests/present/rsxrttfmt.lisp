;;;; rsxrttfmt.lisp - RSX RTT channel swizzle for X8R8G8B8_Z/O, A8B8G8R8->A8R8G8B8, and R8G8B8A8_UNORM->R32_SFLOAT view bitcast.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun rtt-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defun rtt-swizzle (tex surf)
  (list (isa.rsx:rsx-rtt-channel tex 0 surf)
        (isa.rsx:rsx-rtt-channel tex 1 surf)
        (isa.rsx:rsx-rtt-channel tex 2 surf)
        (isa.rsx:rsx-rtt-channel tex 3 surf)))

(let ((z (gfx-code component-swizzle zero))
      (o (gfx-code component-swizzle one))
      (r (gfx-code component-swizzle r))
      (g (gfx-code component-swizzle g))
      (b (gfx-code component-swizzle b))
      (a (gfx-code component-swizzle a)))
  ;; 1. X8R8G8B8_Z/O sampled as A8R8G8B8 forces alpha to zero / one
  (rtt-check "X8R8G8B8_Z -> A8R8G8B8 forces alpha zero" (rtt-swizzle #x10085 #x12004) (list r g b z))
  (rtt-check "X8R8G8B8_O -> A8R8G8B8 forces alpha one"  (rtt-swizzle #x10085 #x12005) (list r g b o))
  (rtt-check "A8R8G8B8   -> A8R8G8B8 keeps alpha"       (rtt-swizzle #x10085 #x12008) (list r g b a))
  ;; 2. A8B8G8R8 / X8B8G8R8_Z/O sampled as A8R8G8B8 swaps R and B (and respects X alpha)
  (rtt-check "A8B8G8R8   -> A8R8G8B8 swaps R/B"         (rtt-swizzle #x10085 #x12010) (list b g r a))
  (rtt-check "X8B8G8R8_Z -> A8R8G8B8 swaps R/B, alpha 0" (rtt-swizzle #x10085 #x1200E) (list b g r z))
  (rtt-check "X8B8G8R8_O -> A8R8G8B8 swaps R/B, alpha 1" (rtt-swizzle #x10085 #x1200F) (list b g r o))
  ;; 3. D8R8G8B8 always forces alpha one, while still swapping R/B for A8B8G8R8
  (rtt-check "X8R8G8B8_Z -> D8R8G8B8 forces alpha one"  (rtt-swizzle #x1009E #x12004) (list r g b o))
  (rtt-check "A8B8G8R8   -> D8R8G8B8 swaps R/B, alpha 1" (rtt-swizzle #x1009E #x12010) (list b g r o))
  ;; 4. X1R5G5B5_Z/O sampled as A1R5G5B5 forces alpha zero / one
  (rtt-check "X1R5G5B5_Z -> A1R5G5B5 forces alpha zero" (rtt-swizzle #x10082 #x12001) (list r g b z))
  (rtt-check "X1R5G5B5_O -> A1R5G5B5 forces alpha one"  (rtt-swizzle #x10082 #x12002) (list r g b o)))

;; 5. present-vkgfx-rtt-view-format bitcast for VK_FORMAT_R8G8B8A8_UNORM
(let ((rgba (vk-value VK_FORMAT_R8G8B8A8_UNORM))
      (bgra (vk-value VK_FORMAT_B8G8R8A8_UNORM))
      (r32f (vk-value VK_FORMAT_R32_SFLOAT))
      (rg16f (vk-value VK_FORMAT_R16G16_SFLOAT)))
  (rtt-check "R8G8B8A8_UNORM -> X32_FLOAT bitcasts to R32_SFLOAT"
             (present-vkgfx-rtt-view-format rgba #x1009C) r32f)
  (rtt-check "R8G8B8A8_UNORM -> Y16_X16_FLOAT bitcasts to R16G16_SFLOAT"
             (present-vkgfx-rtt-view-format rgba #x1009F) rg16f)
  (rtt-check "R8G8B8A8_UNORM -> A8R8G8B8 keeps R8G8B8A8_UNORM (swizzle swaps R/B)"
             (present-vkgfx-rtt-view-format rgba #x10085) rgba)
  (rtt-check "B8G8R8A8_UNORM -> X32_FLOAT bitcasts to R32_SFLOAT"
             (present-vkgfx-rtt-view-format bgra #x1009C) r32f)
  (rtt-check "R32_SFLOAT -> A8R8G8B8 bitcasts to B8G8R8A8_UNORM"
             (present-vkgfx-rtt-view-format r32f #x10085) bgra))
