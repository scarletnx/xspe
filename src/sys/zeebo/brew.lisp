;;;; brew.lisp - Zeebo BREW vtable + SWI HLE (IShell, IDisplay, IHeap, ISound, IGLES).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds in-memory BREW COM-style interface instances and vtables at +BREW-OBJ-BASE+
;;;; whose vtable entries point to ARMv6 trampoline stubs (SWI #imm; BX LR) at +BREW-STUB-BASE+.
;;;; A BREW .MOD entry point receives R0 = +ISHELL-PTR+ (IShell*), R1 = module class ID.

(in-package :sys.zeebo)

(defconstant +heap-init+ #x00800000)
(defconstant +heap-top+  #x01E00000)

(declaim (type u32 *brew-heap* *brew-class-id*))
(defparameter *brew-heap* +heap-init+)
(defparameter *brew-class-id* 0)

(defun brew-reset ()
  (setq *brew-heap* +heap-init+ *brew-class-id* 0)
  nil)

(defun emit-trampoline (slot swi-num)
  "Write two-word ARM trampoline at +BREW-STUB-BASE+ + 8*SLOT: SWI #swi-num; BX LR -> address."
  (declare (type u32 slot swi-num))
  (let ((addr (+ +brew-stub-base+ (* slot 8))))
    (declare (type u32 addr))
    (zb-write32 addr (logior #xEF000000 (logand swi-num #xFFFFFF)))
    (zb-write32 (+ addr 4) #xE12FFF1E)       ; BX LR
    addr))

(defun install-iface (obj-ptr base-slot base-swi count)
  "Build a BREW interface object at OBJ-PTR with vtable at OBJ-PTR+16 and COUNT method trampolines."
  (declare (type u32 obj-ptr base-slot base-swi count))
  (let ((vtbl (+ obj-ptr 16)))
    (declare (type u32 vtbl))
    (zb-write32 obj-ptr vtbl)                ; obj->pvtbl = vtbl
    (zb-write32 (+ obj-ptr 4) 1)             ; refcount = 1
    (dotimes (i count)
      (zb-write32 (+ vtbl (* i 4)) (emit-trampoline (+ base-slot i) (+ base-swi i)))))
  nil)

(defun brew-install-tables ()
  "Populate IShell, IDisplay, IHeap, ISound and IGLES objects, vtables and ARM trampolines in SDRAM."
  ;; IShell (SWI 0x10..0x15): AddRef, Release, CreateInstance, GetDeviceInfo, GetUpTimeMS, CloseApplet
  (install-iface +ishell-ptr+   0  #x10 6)
  ;; IDisplay (SWI 0x20..0x25): AddRef, Release, GetDeviceBitmap, ClearScreen, FillRect, Update
  (install-iface +idisplay-ptr+ 8  #x20 6)
  ;; IHeap (SWI 0x30..0x33): AddRef, Release, Malloc, Free
  (install-iface +iheap-ptr+    16 #x30 4)
  ;; ISound (SWI 0x40..0x42): AddRef, Release, WritePCM
  (install-iface +isound-ptr+   24 #x40 3)
  ;; IGLES (SWI 0x50..0x55): AddRef, Release, glClearColor, glClear, glDrawRect, eglSwapBuffers
  (install-iface +igles-ptr+    32 #x50 6)
  nil)

(defun fb-fill-rect (x y w h rgb565)
  "Fill an RGB565 rectangle clipped to the active MDP framebuffer."
  (declare (type u32 x y w h) (type u16 rgb565))
  (let ((x1 (min *mdp-w* (+ x w)))
        (y1 (min *mdp-h* (+ y h)))
        (base *mdp-fb-addr*)
        (stride *mdp-stride*))
    (declare (type u32 x1 y1 base stride))
    (loop for py from y below y1 do
      (let ((row (+ base (* py stride))))
        (declare (type u32 row))
        (loop for px from x below x1 do
          (zb-write16 (wrap 32 (+ row (* px 2))) rgb565)))))
  nil)

(defun rgb888-to-rgb565 (r g b)
  (declare (type u8 r g b))
  (logior (ash (ash r -3) 11) (ash (ash g -2) 5) (ash b -3)))

(defun brew-svc (cpu num)
  "Dispatch BREW vtable / SWI call NUM on CPU."
  (declare (type arm cpu) (type u32 num))
  (setq *brew-calls* (+ *brew-calls* 1))
  (let ((r0 (aref (arm-r cpu) 0))
        (r1 (aref (arm-r cpu) 1))
        (r2 (aref (arm-r cpu) 2))
        (r3 (aref (arm-r cpu) 3)))
    (declare (type u32 r0 r1 r2 r3) (ignorable r0))
    (case num
      ;; ---- IShell ----
      (#x10 (setf (aref (arm-r cpu) 0) 2))         ; AddRef
      (#x11 (setf (aref (arm-r cpu) 0) 1))         ; Release
      (#x12                                           ; CreateInstance(pIShell, clsId, ppObj)
       (let ((ptr (case r1
                    (#.+clsid-display+ +idisplay-ptr+)
                    (#.+clsid-heap+    +iheap-ptr+)
                    (#.+clsid-sound+   +isound-ptr+)
                    (#.+clsid-gles+    +igles-ptr+)
                    (otherwise 0))))
         (declare (type u32 ptr))
         (if (/= ptr 0)
             (progn (when (/= r2 0) (zb-write32 r2 ptr))
                    (setf (aref (arm-r cpu) 0) 0)) ; SUCCESS
             (setf (aref (arm-r cpu) 0) 1))))      ; ECLASSNOTSUPPORT
      (#x13                                           ; GetDeviceInfo(pIShell, pInfo)
       (when (/= r1 0)
         (zb-write32 r1 *mdp-w*)
         (zb-write32 (wrap 32 (+ r1 4)) *mdp-h*)
         (zb-write32 (wrap 32 (+ r1 8)) +ram-size+)
         (zb-write32 (wrap 32 (+ r1 12)) *brew-class-id*))
       (setf (aref (arm-r cpu) 0) 0))
      (#x14                                           ; GetUpTimeMS(pIShell)
       (setf (aref (arm-r cpu) 0) (wrap 32 (floor (zeebo-clock-usec) 1000))))
      (#x15                                           ; CloseApplet(pIShell, exitCode)
       (setq *exit-code* r1 *zeebo-stop* 2)
       (setf (aref (arm-r cpu) 0) 0))

      ;; ---- IDisplay ----
      (#x20 (setf (aref (arm-r cpu) 0) 2))         ; AddRef
      (#x21 (setf (aref (arm-r cpu) 0) 1))         ; Release
      (#x22                                           ; GetDeviceBitmap(pIDisplay) -> VRAM base
       (setf (aref (arm-r cpu) 0) *mdp-fb-addr*))
      (#x23                                           ; ClearScreen(pIDisplay, rgb565)
       (fb-fill-rect 0 0 *mdp-w* *mdp-h* (logand r1 #xFFFF))
       (setf (aref (arm-r cpu) 0) 0))
      (#x24                                           ; FillRect(pIDisplay, x|y<<16, w|h<<16, rgb565)
       (fb-fill-rect (logand r1 #xFFFF) (ash r1 -16)
                     (logand r2 #xFFFF) (ash r2 -16)
                     (logand r3 #xFFFF))
       (setf (aref (arm-r cpu) 0) 0))
      (#x25                                           ; Update(pIDisplay)
       (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1)
             *vic-status* (logior *vic-status* 1))
       (zeebo-present-frame)
       (setf (aref (arm-r cpu) 0) (wrap 32 *frames*)))

      ;; ---- IHeap ----
      (#x30 (setf (aref (arm-r cpu) 0) 2))
      (#x31 (setf (aref (arm-r cpu) 0) 1))
      (#x32                                           ; Malloc(pIHeap, size)
       (let* ((sz (logand (+ (max r1 16) 15) #xFFFFFFF0))
              (ptr *brew-heap*))
         (declare (type u32 sz ptr))
         (if (<= (+ ptr sz) +heap-top+)
             (progn (setq *brew-heap* (+ ptr sz))
                    (setf (aref (arm-r cpu) 0) ptr))
             (setf (aref (arm-r cpu) 0) 0))))
      (#x33 (setf (aref (arm-r cpu) 0) 0))         ; Free

      ;; ---- ISound ----
      (#x40 (setf (aref (arm-r cpu) 0) 2))
      (#x41 (setf (aref (arm-r cpu) 0) 1))
      (#x42                                           ; WritePCM(pISound, buf, samples)
       (setq *audio-samples* (wrap 32 (+ *audio-samples* r2)))
       (setf (aref (arm-r cpu) 0) *audio-samples*))

      ;; ---- IGLES (Adreno 130 GLES 1.x HLE) ----
      (#x50 (setf (aref (arm-r cpu) 0) 2))
      (#x51 (setf (aref (arm-r cpu) 0) 1))
      (#x52                                           ; glClearColor(pIGLES, r8, g8, b8)
       (setq *gles-clear-rgb565* (rgb888-to-rgb565 (logand r1 #xFF) (logand r2 #xFF) (logand r3 #xFF)))
       (setf (aref (arm-r cpu) 0) 0))
      (#x53                                           ; glClear(pIGLES, mask)
       (fb-fill-rect 0 0 *mdp-w* *mdp-h* (logand *gles-clear-rgb565* #xFFFF))
       (setq *gles-draws* (+ *gles-draws* 1))
       (setf (aref (arm-r cpu) 0) 0))
      (#x54                                           ; glDrawRect(pIGLES, x|y<<16, w|h<<16, rgb565)
       (fb-fill-rect (logand r1 #xFFFF) (ash r1 -16)
                     (logand r2 #xFFFF) (ash r2 -16)
                     (logand r3 #xFFFF))
       (setq *gles-draws* (+ *gles-draws* 1))
       (setf (aref (arm-r cpu) 0) 0))
      (#x55                                           ; eglSwapBuffers(pIGLES)
       (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1)
             *vic-status* (logior *vic-status* 1))
       (zeebo-present-frame)
       (setf (aref (arm-r cpu) 0) 1))

      (otherwise
       (setf (aref (arm-r cpu) 0) #xFFFFFFFF))))
  nil)
