;;;; bufplan.lisp - the zero-copy solver (src/core/bufplan.lisp) on the PS2 GS picture's flow of four hosts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture (640 x 448 x 4 bytes = 1146880) from the producer's buffer to the screen and, with frame hashes,
;;;; the CPU's hash. One description of the flow; each host's facts give its plan. Today's passes are the code's
;;;; (docs: the PR that adds this file): amdgpu copies the output slice into a picture array per word, that into
;;;; the window per pixel, and reads the slice again for the hash; sw copies its output to the window per pixel and
;;;; reads it again for the hash; the Adreno writes the CPU's picture into a write-combined buffer per pixel that its
;;;; 2D engine copies to a UBWC scanout buffer; Vulkan blits its device image to the swapchain and copies it to
;;;; cached memory for the hash. No CPU rate is measured yet, so most choices are made by dominance: a plan that
;;;; is no more than another in every term.

(in-package :core)


;; ---- amdgpu: the output slice is in cached host memory (GTT), written by the GPU, a ring of 3 ----------------
(define-buffer-host :amdgpu
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote)
             (:host-wc :where :host :cpu :wc :gpu :remote)
             (:device :where :device :cpu :none :gpu :local)
             (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :swap) nil) ((:cpu :hash) nil)
          ((:call :ffi) nil) ((:window :import) nil))
  :classes (:window-dmabuf :frame-hashes)
  :in-flight 3)
;; the picture shader writes either channel order at the same price
(define-buffer :amdgpu out :memory :host-cached :writer :gpu :ring 3
  :layouts (((:xr24 :linear)) ((:xb24 :linear))))
(define-buffer :amdgpu am-pic :memory :system :writer :cpu :ring 1 :layouts (((:xb24 :linear))))
(define-buffer-flow :amdgpu gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear) (:xb24 :linear))
                                  :terms (((:window :import) :n 1)) :hold 1 :when :window-dmabuf :available nil)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :convert (((:xb24 :linear) ((:cpu :swap) :bytes 1)))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xr24 :linear) (:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-am-pic ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))
          (:am-pic-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1)
                             ((:cpu :swap) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1)))
  :intermediates (am-pic))
;; every class: the screen takes the slice by a copy in its own channel order (no swap), the hash is fused into
;; that read, the picture array is elided; dma-buf is refused (not written yet)
(bufplan-table :amdgpu 'gs-picture)

;; ---- the same, once the dma-buf export is written: which way is cheaper needs rates --------------------------
(define-buffer-host :amdgpu-next
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :hash) nil) ((:call :ffi) nil)
          ((:window :import) nil))
  :classes (:window-dmabuf)
  :in-flight 3)
(define-buffer :amdgpu-next out :memory :host-cached :writer :gpu :ring 3 :layouts (((:xr24 :linear))))
(define-buffer-flow :amdgpu-next gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear)) :terms (((:window :import) :n 1)) :hold 1
                                  :when :window-dmabuf)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t))))
  :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))))
;; with a dma-buf window, an import against a copy: no rate measured, so the plan names them and keeps today
(bufplan-table :amdgpu-next 'gs-picture)
;; measured (the numbers here are the test's): an import of 40 us against 1146880 bytes read and written at 10 GB/s
;; (100000 fs a byte each: 229 us) and a call of 5 ns: the import wins, and its hold of one frame is checked on the ring of 3
(define-buffer-host :amdgpu-next
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) 100000) ((:cpu :write :cached) 100000) ((:cpu :hash) nil) ((:call :ffi) 5000000)
          ((:window :import) 40000000000))
  :classes (:window-dmabuf)
  :in-flight 3)
(define-buffer :amdgpu-next out :memory :host-cached :writer :gpu :ring 3 :layouts (((:xr24 :linear))))
(define-buffer-flow :amdgpu-next gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear)) :terms (((:window :import) :n 1)) :hold 1
                                  :when :window-dmabuf)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t))))
  :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))))
(bufplan-table :amdgpu-next 'gs-picture)

;; ---- Vulkan: a device-local image; the swapchain's own layout is reached by a blit ---------------------------
;; the GPU copy's rate is navi22's measured vkCmdCopyBuffer, src device-local (1750 fs a byte)
(define-buffer-host :vk
  :memories ((:device :where :device :cpu :none :gpu :local) (:host-cached :where :host :cpu :cached :gpu :remote))
  :rates (((:gpu :copy :device) (:fit "navi22" "vkCmdCopyBuffer" "src device-local"))
          ((:cpu :read :cached) nil) ((:cpu :hash) nil))
  :classes (:swapchain-storage :frame-hashes)
  :in-flight 2)
(define-buffer :vk raster-out :memory :device :writer :gpu :ring 1 :layouts (((:rgba8 :optimal))))
(define-buffer-flow :vk gs-picture :from raster-out :bytes 1146880
  :consumers ((:screen
               :options ((:storage :via :import :layouts ((:rgba8 :optimal)) :when :swapchain-storage :available nil)
                         (:blit :via :copy :convert (((:rgba8 :optimal) ((:gpu :copy :device) :bytes 1))))))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:rgba8 :linear)) :reads-source t)
                         (:readback :via :copy
                                    :convert (((:rgba8 :optimal) ((:gpu :copy :device) :bytes 1)
                                               ((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1)))))))
  :today ((:blit ((:gpu :copy :device) :bytes 1))
          (:hash :when :frame-hashes ((:gpu :copy :device) :bytes 1) ((:cpu :read :cached) :bytes 1)
                 ((:cpu :hash) :bytes 1))))
;; the plan is today's: the image is the GPU's, the swapchain's layout needs the blit, the CPU's hash a copy to
;; cached memory (the in-place read is refused: the CPU cannot reach the image)
(bufplan-table :vk 'gs-picture)

;; ---- sw: the CPU's output in cached memory, RGBA bytes; the window wants BGRX -------------------------------
(define-buffer-host :sw
  :memories ((:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :swap) nil) ((:cpu :hash) nil)
          ((:call :ffi) nil))
  :classes (:frame-hashes)
  :in-flight 1)
(define-buffer :sw swg-out :memory :system :writer :cpu :ring 3 :layouts (((:xb24 :linear))))
(define-buffer-flow :sw gs-picture :from swg-out :bytes 1146880
  :consumers ((:screen
               :options ((:shm :via :copy :layouts ((:xr24 :linear))
                               :convert (((:xb24 :linear) ((:cpu :swap) :bytes 1)))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xr24 :linear) (:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1)
                          ((:cpu :swap) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))))
;; a conversion the window forces (the swap), one span; the hash fused into it
(bufplan-table :sw 'gs-picture)

;; ---- Adreno: the CPU's picture goes through a write-combined buffer to the 2D engine and a scanout buffer ----
;; the scanout's layout is a weight, the backend's: UBWC is fetched for less than linear (relative, not measured)
(define-buffer-host :adreno
  :memories ((:system :where :host :cpu :cached :gpu :none) (:host-wc :where :host :cpu :wc :gpu :local))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :wc) nil) ((:cpu :hash) nil) ((:call :ffi) nil)
          ((:gpu :2d :ubwc) 1) ((:gpu :2d :linear) 2))
  :classes (:frame-hashes)
  :in-flight 1)
(define-buffer :adreno swg-out :memory :system :writer :cpu :ring 3 :layouts (((:xb24 :linear))))
(define-buffer-flow :adreno gs-picture :from swg-out :bytes 1146880
  :consumers ((:screen
               :options ((:scanout-ubwc :via :copy
                                        :convert (((:xb24 :linear) ((:gpu :2d :ubwc) :bytes 1)))
                                        :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :wc) :bytes 1)
                                                ((:call :ffi) :n 1))
                                        :reads-source t)
                         (:scanout-linear :via :copy
                                          :convert (((:xb24 :linear) ((:gpu :2d :linear) :bytes 1)))
                                          :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :wc) :bytes 1)
                                                  ((:call :ffi) :n 1))
                                          :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-wc ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :wc) :bytes 1))
          (:2d-to-scanout ((:gpu :2d :ubwc) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))))
;; the native scanout layout (UBWC) by its weight, the CPU's pass one span, the hash fused into it
(bufplan-table :adreno 'gs-picture)

;; ---- the check on its own: what it catches --------------------------------------------------------------------
(defun check (title depth in-flight hold ob)
  (format t "check ~A: ~(~A~)~{ ~A~}~%" title (car (bufplan-check depth in-flight hold ob))
          (cdr (bufplan-check depth in-flight hold ob))))
(check "ring 3, 3 in flight, read at retire" 3 3 0 '(:fence-before-read :release-before-reuse))
(check "the same, the read not waiting for the fence" 3 3 0 '(:release-before-reuse))
(check "the same, the slot written again without waiting for the reader" 3 3 0 '(:fence-before-read))
(check "a window that holds a frame, ring of 1" 1 1 1 '(:fence-before-read :release-before-reuse))
(check "a window that holds a frame, ring of 2" 2 1 1 '(:fence-before-read :release-before-reuse))

;; ---- what the backend's code writes --------------------------------------------------------------------------
;; one clause a way; with no test when the plan is the same in every class, a switch on the class when not
(defun show-way ()
  (bufplan-case (:amdgpu gs-picture :screen) (:dmabuf "dmabuf") (:shm "shm") (:today "today")))
(defun hash-way ()
  (bufplan-case (:amdgpu gs-picture :hash) (:fused "fused") (:in-place "in place") (:inactive "off")))
(dotimes (c 4)
  (bufplan-set-class :amdgpu :window-dmabuf (logand c 1))
  (bufplan-set-class :amdgpu :frame-hashes (ash c -1))
  (format t "amdgpu class ~D: screen ~A, hash ~A~%" c (show-way) (hash-way)))
;; each clause's body once in an expansion: a choice that follows one fact tests its bit; else the classes of a
;; clause are grouped in one CASE arm, the last group the fallthrough
(defun copies (x tree)
  (cond ((equal x tree) 1) ((consp tree) (+ (copies x (car tree)) (copies x (cdr tree)))) (t 0)))
(let ((e (macroexpand-1 '(bufplan-case (:amdgpu gs-picture :hash) (:fused "fused") (:in-place "in place")
                                       (:inactive "off")))))
  (format t "hash: ~S~%  copies: fused ~D, in place ~D, off ~D~%" e (copies "fused" e) (copies "in place" e)
          (copies "off" e)))
(let ((e (bufplan-class-switch (bufplan-host :amdgpu) '(:a :b :b :c) (lambda (k) (list :body k)))))
  (format t "three ways over four classes: ~S~%  copies: a ~D, b ~D, c ~D~%" e (copies '(:body :a) e)
          (copies '(:body :b) e) (copies '(:body :c) e)))
