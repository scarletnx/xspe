;;;; hda.lisp - tests for the T210's HDA controller (7003_0000h): a verb through CORB and RIRB in memory behind the
;;;; SMMU, its interrupt (SPI 81) at the GIC, the bridge's interrupt mask, and an address with no codec.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun w32 (pa v) (soc-write32 pa v #xFFFFFFFF))
(defun r32 (pa) (soc-read32 pa))
(defun hw (off v) (w32 (+ #x70038000 off) v))
(defun hr (off) (r32 (+ #x70038000 off)))
(defun irq-level () "the line at the GIC: IRQ 113 pending" (soc-advance 1) (ldb (byte 1 17) (r32 #x5004120C)))

(defconstant +corb+ #x80010000)
(defconstant +rirb+ #x80011000)

(defun verb (n cmd) "command CMD as the CORB's entry N"
  (w32 (+ +corb+ (* 4 n)) cmd)
  (hw #x48 n))

(soc-reset)
(w32 #x50041000 1)                      ; the distributor on, IRQ 113 enabled
(w32 #x5004110C #x00020000)

;; the bridge on, the controller out of reset: the codec at address 3 reports itself
(w32 #x70030180 1)
(hw #x08 1)
(check "the codec's bit in STATESTS" (ldb (byte 16 16) (hr #x0C)) 8)
(hw #x0C #x7FFF0000)

;; the rings behind the SMMU: device addresses 1000_1000h and 1000_2000h, one table, ASID 5
(w32 #x80020000 0) (w32 (+ #x80020000 (* 4 #x40)) #xF0080021)  ; the directory's entry 40h: the table at 8002_1000h
(w32 (+ #x80021000 (* 4 1)) #xE0080010)
(w32 (+ #x80021000 (* 4 2)) #xE0080011)
(w32 #x7001901C 5) (w32 #x70019020 #xE0080020)
(w32 #x70019254 #x80000005)
(w32 #x70019010 1)
(hw #x40 #x10001000) (hw #x44 0) (hw #x4C #x00020002)
(hw #x50 #x10002000) (hw #x54 0) (hw #x58 #x00C08000) (hw #x58 #x00C00000) (hw #x5C #x00020003)
(hw #x20 #xC0000000)

;; one command, RINTCNT 192: the interrupt comes since no further response does
(verb 1 #x300F0000)
(check "the response: the codec's vendor and device" (r32 (+ +rirb+ 8)) #x10DE0029)
(check "the response's codec address" (r32 (+ +rirb+ 12)) 3)
(check "RIRBWP" (logand (hr #x58) #xFF) 1)
(check "RINTFL" (ldb (byte 1 8) (hr #x5C)) 1)
(check "INTSTS" (hr #x24) #xC0000000)
(check "no interrupt while the bridge masks it" (irq-level) 0)
(w32 #x70030188 #x00010000)
(check "the interrupt at the GIC" (irq-level) 1)
(hw #x5C #x00020103)
(check "RINTFL cleared" (ldb (byte 1 8) (hr #x5C)) 0)

;; nobody at address 0
(verb 2 #x000F0000)
(check "CORBRP follows" (ldb (byte 8 16) (hr #x48)) 2)
(check "no response, no interrupt" (list (logand (hr #x58) #xFF) (ldb (byte 1 8) (hr #x5C))) '(1 0))
