;;;; dev.lisp - unit tests for FM Towns Marty memory map, video compositor, I/O ports and loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :tests.towns.dev
  (:use :cl :core :lib :isa.i386 :sys.towns))

(in-package :tests.towns.dev)

(declaim (type u32 *fails*))
(defparameter *fails* 0)

(defun check (name ok)
  (unless ok
    (setq *fails* (+ *fails* 1))
    (host-write-string "FAIL ")
    (host-write-string name)
    (host-newline))
  nil)

(defun run-tests ()
  (towns-reset)

  ;; 1. Physical RAM, VRAM, Sprite RAM, CMOS read/write
  (phys-write #x00012340 4 #xCAFEBABE)
  (check "ram-rw" (= (phys-read #x00012340 4) #xCAFEBABE))
  (phys-write (+ +vram-base+ #x100) 2 #x03E0)
  (check "vram-rw" (= (phys-read (+ +vram-base+ #x100) 2) #x03E0))
  (phys-write (+ +sram-base+ #x20) 4 #x11223344)
  (check "sram-rw" (= (phys-read (+ +sram-base+ #x20) 4) #x11223344))
  (phys-write (+ +cmos-base+ 4) 2 #xBEEF)
  (check "cmos-rw" (= (phys-read (+ +cmos-base+ 4) 2) #xBEEF))

  ;; 2. I/O ports: Machine ID, 1 us timer, joypads, CRTC, palette
  (check "id-port" (= (hw-port-in #x0030 16) #x0004))
  (setq *ticks* 1600)
  (check "timer-1us" (= (hw-port-in #x0026 16) 100))
  (hw-set-pad 0 #xAA)
  (check "pad1" (= (hw-port-in #x04D0 8) #xAA))
  (hw-port-out #x0440 8 5)
  (hw-port-out #x0442 16 #x1234)
  (check "crtc-rw" (= (hw-port-in #x0442 16) #x1234))

  ;; 3. Video compositor: GRB555, 256-colour indexed, Layer 1 overlay & 16x16 sprite
  (towns-reset)
  ;; GRB555 red (0x03E0) at (0,0), green (0x7C00) at (1,0), blue (0x001F) at (2,0)
  (phys-write +vram-base+ 2 #x03E0)
  (phys-write (+ +vram-base+ 2) 2 #x7C00)
  (phys-write (+ +vram-base+ 4) 2 #x001F)
  (video-render)
  (check "grb555-red" (= (towns-screen-rgb 0 0) #xFF0000))
  (check "grb555-green" (= (towns-screen-rgb 1 0) #x00FF00))
  (check "grb555-blue" (= (towns-screen-rgb 2 0) #x0000FF))

  ;; 256-colour mode on Layer 0 with custom palette entry 7 = #112233
  (hw-port-out #xFD90 8 7)
  (hw-port-out #xFD94 8 #x11)
  (hw-port-out #xFD96 8 #x22)
  (hw-port-out #xFD92 8 #x33)
  (hw-port-out #xFDA0 8 #x02)                ; Layer 0 = 8bpp 256-colour
  (phys-write +vram-base+ 1 7)
  (video-render)
  (check "pal-8bpp" (= (towns-screen-rgb 0 0) #x112233))

  ;; 4. Sprite 16-colour indexed rendering with H-flip
  (hw-port-out #x0450 8 6)
  (hw-port-out #x0452 8 #x80)                ; enable sprites
  ;; Sprite 0 at (10, 10), pattern 2 (offset 256), indexed colour table 1 (offset 32)
  (phys-write +sram-base+ 2 10)
  (phys-write (+ +sram-base+ 2) 2 10)
  (phys-write (+ +sram-base+ 4) 2 2)
  (phys-write (+ +sram-base+ 6) 2 #x8001)
  ;; Colour table 1, index 3 = pure yellow (G=31, R=31, B=0 -> #x7FE0)
  (phys-write (+ +sram-base+ 32 6) 2 #x7FE0)
  ;; Pattern 2 pixel (0,0) = low nibble 3
  (phys-write (+ +sram-base+ 256) 1 #x03)
  (video-render)
  (check "sprite-4bpp" (= (towns-screen-rgb 10 10) #xFFFF00))

  ;; 5. Phar Lap MP loader test
  (towns-reset)
  (let ((mp (make-array 64 :element-type 'u8 :initial-element 0)))
    (setf (aref mp 0) #x4D (aref mp 1) #x50  ; "MP"
          (aref mp 2) 64 (aref mp 4) 1       ; 64 bytes total
          (aref mp 8) 2                      ; header = 2 paras (32 bytes)
          (aref mp #x14) #x00 (aref mp #x15) #x00 ; EIP offset 0 -> +default-load+
          (aref mp 32) #x90 (aref mp 33) #xCC)
    (check "mp-load" (= (towns-load-bytes mp 64) 0))
    (check "mp-fmt" (= *image-fmt* 1))
    (check "mp-byte" (= (phys-read #x00010000 1) #x90)))

  (check "zero-unmapped" (= (+ *unmapped-reads* *unmapped-writes* *port-unmapped*) 0))
  (say 0 "towns_dev: " (udec *fails*) " failures")
  nil)

(run-tests)
