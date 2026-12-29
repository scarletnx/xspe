;;;; x16fmt.lisp - colour formats never plan onto depth/stencil hosts, and R16_UNORM is optional with colour repack fallback.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vk)

(defun x16-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defun x16-swizzle (code)
  (list (vk-texture-channel code 0) (vk-texture-channel code 1)
        (vk-texture-channel code 2) (vk-texture-channel code 3)))

(let ((x16 (core:texfmt-find #x10094))
      (d16 (core:texfmt-find #x10092)))
  ;; 1. Spec/dynamic mode: X16 colour format never plans onto D16_UNORM; fallback is R32_SFLOAT :repack,
  ;;    optional native plan is R16_UNORM (:swap 2). Depth16 still plans onto D16_UNORM.
  (let ((bp (vk-plan x16 :texture))
        (op (vk-optional-plan x16 :texture))
        (dp (vk-plan d16 :texture)))
    (x16-check "spec X16 base plan is colour"
               (list (core:tf-name (getf bp :host)) (getf bp :transform) (vk-depth-format-p (core:tf-code (getf bp :host))))
               '("VK_FORMAT_R32_SFLOAT" :repack nil))
    (x16-check "spec X16 optional plan is R16_UNORM"
               (list (and op (core:tf-name (getf op :host))) (and op (getf op :transform)))
               '("VK_FORMAT_R16_UNORM" (:swap 2)))
    (x16-check "spec DEPTH16 still uses D16_UNORM"
               (list (core:tf-name (getf dp :host)) (getf dp :transform))
               '("VK_FORMAT_D16_UNORM" (:swap 2))))

  ;; 2. Dynamic runtime pick: R16_UNORM present on device -> native R16_UNORM (:swap 2, 2 bytes)
  (let ((present:*ref-missing-formats* nil))
    (present::present-pick-formats)
    (x16-check "pick-on X16 uses R16_UNORM"
               (list (vk-format-of #x10094 :texture)
                     (vk-format-transform #x10094 :texture)
                     (vk-format-host-bytes #x10094 :texture)
                     (x16-swizzle #x10094))
               (list (vk-find-value "VK_FORMAT_R16_UNORM") 2 2 '(2 3 2 3))))

  ;; 3. Dynamic runtime pick: R16_UNORM absent on device -> colour fallback R32_SFLOAT (:repack, 4 bytes), never D16_UNORM
  (let ((present:*ref-missing-formats* (list (vk-find-value "VK_FORMAT_R16_UNORM"))))
    (present::present-pick-formats)
    (x16-check "pick-off X16 falls back to R32_SFLOAT"
               (list (vk-format-of #x10094 :texture)
                     (vk-format-transform #x10094 :texture)
                     (vk-format-host-bytes #x10094 :texture)
                     (x16-swizzle #x10094))
               (list (vk-find-value "VK_FORMAT_R32_SFLOAT") 1 4 '(2 3 2 3))))

  ;; 4. Device mode WITH R16_UNORM: direct vk-plan on R16_UNORM, no optional plan
  (setf (gethash :model *vk-format-support*) "device"
        (gethash "VK_FORMAT_R16_UNORM" *vk-format-support*) '(:sampled :filter :transfer-dst :transfer-src))
  (vk-register-formats)
  (clrhash *vk-plans*)
  (let ((pl (vk-plan x16 :texture))
        (op (vk-optional-plan x16 :texture)))
    (x16-check "device-r16 X16 direct R16_UNORM"
               (list (core:tf-name (getf pl :host)) (getf pl :transform) op)
               '("VK_FORMAT_R16_UNORM" (:swap 2) nil)))

  ;; 5. Device mode WITHOUT R16_UNORM (D16_UNORM still supported): colour fallback R32_SFLOAT, never D16_UNORM
  (remhash "VK_FORMAT_R16_UNORM" *vk-format-support*)
  (vk-register-formats)
  (clrhash *vk-plans*)
  (let ((pl (vk-plan x16 :texture))
        (op (vk-optional-plan x16 :texture))
        (dp (vk-plan d16 :texture)))
    (x16-check "device-no-r16 X16 never picks D16_UNORM"
               (list (core:tf-name (getf pl :host)) (getf pl :transform) (vk-depth-format-p (core:tf-code (getf pl :host))) op)
               '("VK_FORMAT_R32_SFLOAT" :repack nil nil))
    (x16-check "device-no-r16 DEPTH16 still picks D16_UNORM"
               (list (core:tf-name (getf dp :host)) (getf dp :transform))
               '("VK_FORMAT_D16_UNORM" (:swap 2)))))
