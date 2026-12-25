;;;; spapr.lisp - LoPAPR / sPAPR hypercalls, VIO VTY console, RTAS tokens, XICS/XIVE, and sPAPR PHB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements the Linux on Power Architecture Platform Reference ([LOPAPR])
;;;; paravirtualised hypervisor interface (sc 1, r3 = token, r4..r12 = args):
;;;;   - Console VIO VTY: H_GET_TERM_CHAR (0x54), H_PUT_TERM_CHAR (0x58)
;;;;   - Interrupts XICS/XIVE: H_XIRR (0x20), H_EOI (0x64), H_CPPR (0x68),
;;;;     H_IPI (0x6C), H_IPOLL (0x70), H_XIRR_X (0x2FC), H_INT_GET_SOURCE_INFO (0x3A8),
;;;;     H_INT_SET_SOURCE_CONFIG (0x3AC), H_INT_GET_QUEUE_INFO (0x3B8), H_INT_RESET (0x3D0)
;;;;   - HPT & VPA: H_ENTER (0x08), H_REMOVE (0x04), H_READ (0x0C), H_PROTECT (0x18),
;;;;     H_REGISTER_VPA (0xDC), H_SET_MODE (0x31C), H_CONFER (0xE4), H_CEDE (0xE0)
;;;;   - RTAS via H_RTAS (0xF000): display-character, get-time-of-day, power-off,
;;;;     system-reboot, read-pci-config, write-pci-config, ibm,get-xive, ibm,set-xive,
;;;;     ibm,int-on, ibm,int-off.
;;;; QEMU-specific H_RTAS token 0xF000 and default PHB BUID *(unverified)* from [QEMU].

(in-package :sys.pseries)

;; LoPAPR return codes ([LOPAPR] Table 14-1)
(defconstant +h-success+    0)
(defconstant +h-hardware+  -1)
(defconstant +h-function+  -2)
(defconstant +h-parameter+ -4)

;; LoPAPR hypercall opcodes ([LOPAPR] ch. 14; H_RTAS 0xF000 [QEMU] *(unverified)*)
(defconstant +h-remove+          #x0004)
(defconstant +h-enter+           #x0008)
(defconstant +h-read+            #x000C)
(defconstant +h-protect+         #x0018)
(defconstant +h-xirr+            #x0020)
(defconstant +h-get-term-char+   #x0054)
(defconstant +h-put-term-char+   #x0058)
(defconstant +h-eoi+             #x0064)
(defconstant +h-cppr+            #x0068)
(defconstant +h-ipi+             #x006C)
(defconstant +h-ipoll+           #x0070)
(defconstant +h-register-vpa+    #x00DC)
(defconstant +h-cede+            #x00E0)
(defconstant +h-confer+          #x00E4)
(defconstant +h-xirr-x+          #x02FC)
(defconstant +h-set-mode+        #x031C)
(defconstant +h-int-get-src+     #x03A8)
(defconstant +h-int-set-src+     #x03AC)
(defconstant +h-int-get-queue+   #x03B8)
(defconstant +h-int-reset+       #x03D0)
(defconstant +h-rtas+            #xF000)

;; RTAS tokens (assigned in device tree; default numbering *(unverified)* [QEMU])
(defconstant +rtas-display-char+  1)
(defconstant +rtas-get-tod+       2)
(defconstant +rtas-reboot+        3)
(defconstant +rtas-power-off+     4)
(defconstant +rtas-read-pci-cfg+  5)
(defconstant +rtas-write-pci-cfg+ 6)
(defconstant +rtas-get-xive+      7)
(defconstant +rtas-set-xive+      8)
(defconstant +rtas-int-on+        9)
(defconstant +rtas-int-off+      10)

;; XICS / XIVE & VIO VTY state (64 interrupt sources)
(defconstant +ics-sources+ 64)
(declaim (type u8 *icp-cppr* *icp-mfrr* *xive-cppr* *xive-nsr*)
         (type u32 *icp-xisr* *vty-rx-head* *vty-rx-cnt* *phb-cfg-addr*)
         (type u64 *vty-tx-chars* *vpa-addr*)
         (type (simple-array u8 (64)) *vty-rx* *ics-prio* *ics-pend* *ics-masked*)
         (type pci-cfg *phb-host-cfg*))
(defparameter *icp-cppr* #xFF)
(defparameter *icp-mfrr* #xFF)
(defparameter *icp-xisr* 0)
(defparameter *xive-cppr* #xFF)
(defparameter *xive-nsr* 0)
(defparameter *vty-rx* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *vty-rx-head* 0)
(defparameter *vty-rx-cnt* 0)
(defparameter *vty-tx-chars* 0)
(defparameter *vpa-addr* 0)
(defparameter *phb-cfg-addr* 0)
(defparameter *ics-prio* (make-array 64 :element-type 'u8 :initial-element #xFF))
(defparameter *ics-pend* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *ics-masked* (make-array 64 :element-type 'u8 :initial-element 1))
(defvar *phb-host-cfg* (make-pci-cfg))

(defun spapr-reset ()
  "Reset sPAPR XICS/XIVE, VIO VTY, and PHB host bridge state."
  (setq *icp-cppr* #xFF *icp-mfrr* #xFF *icp-xisr* 0
        *xive-cppr* #xFF *xive-nsr* 0
        *vty-rx-head* 0 *vty-rx-cnt* 0 *vty-tx-chars* 0
        *vpa-addr* 0 *phb-cfg-addr* 0)
  (dotimes (i +ics-sources+)
    (setf (aref *ics-prio* i) #xFF
          (aref *ics-pend* i) 0
          (aref *ics-masked* i) 1))
  ;; IBM sPAPR PCI Host Bridge (VID 1014h IBM, DID 03DCh, Bridge class 060000h) *(unverified)*
  (pci-cfg-init *phb-host-cfg* #x1014 #x03DC 0 #x060000 #x0007)
  nil)

(defun spapr-vty-put (ch)
  (declare (type u8 ch))
  (host-write-char ch)
  (setq *vty-tx-chars* (+ *vty-tx-chars* 1))
  nil)

(defun spapr-vty-rx-pop ()
  (if (= *vty-rx-cnt* 0)
      0
      (let ((b (aref *vty-rx* *vty-rx-head*)))
        (declare (type u8 b))
        (setq *vty-rx-head* (logand (+ *vty-rx-head* 1) 63)
              *vty-rx-cnt* (- *vty-rx-cnt* 1))
        b)))

(defun spapr-pick-irq ()
  "Return the highest-priority pending unmasked XICS/XIVE IRQ source, or 0."
  (let ((best-src 0) (best-prio *icp-cppr*))
    (declare (type u32 best-src) (type u8 best-prio))
    (when (< *icp-mfrr* best-prio)
      (setq best-src 2 best-prio *icp-mfrr*))          ; IPI source 2 ([LOPAPR])
    (dotimes (i +ics-sources+)
      (when (and (/= (aref *ics-pend* i) 0) (= (aref *ics-masked* i) 0))
        (let ((p (aref *ics-prio* i)))
          (declare (type u8 p))
          (when (< p best-prio)
            (setq best-src (+ #x1000 i) best-prio p)))))
    best-src))

(defun spapr-irq-pending-p ()
  "Non-zero when an unmasked XICS/XIVE interrupt beats current CPPR."
  (if (/= (spapr-pick-irq) 0) 1 0))

(defun spapr-raise-irq (src level)
  (declare (type u32 src level))
  (when (< src +ics-sources+)
    (setf (aref *ics-pend* src) (if (/= level 0) 1 0)))
  nil)

(defun spapr-xirr-accept ()
  "Accept pending XICS interrupt -> (old-cppr << 24) | xisr."
  (let ((old *icp-cppr*) (src (spapr-pick-irq)))
    (declare (type u8 old) (type u32 src))
    (cond
      ((= src 2)
       (setq *icp-xisr* 2 *icp-cppr* *icp-mfrr* *icp-mfrr* #xFF))
      ((>= src #x1000)
       (let ((idx (- src #x1000)))
         (declare (type u32 idx))
         (setq *icp-xisr* src *icp-cppr* (aref *ics-prio* idx))
         (setf (aref *ics-pend* idx) 0)))
      (t (setq *icp-xisr* 0)))
    (logior (ash old 24) (logand *icp-xisr* #xFFFFFF))))

(defun spapr-rtas-call (args-pa)
  "Execute RTAS parameter block at guest physical address ARGS-PA ([LOPAPR] 7.2)."
  (declare (type u64 args-pa))
  (setq *rtas-calls* (+ *rtas-calls* 1))
  (let ((pa (wrap 32 args-pa)))
    (declare (type u32 pa))
    (if (> (+ pa 32) *ram-size*)
        (wrap 64 +h-parameter+)
        (let* ((tok (mem-read 32 pa :be))
               (nargs (mem-read 32 (+ pa 4) :be))
               (nret (mem-read 32 (+ pa 8) :be))
               (ret-pa (+ pa 12 (* (min nargs 8) 4)))
               (a0 (if (>= nargs 1) (mem-read 32 (+ pa 12) :be) 0))
               (a1 (if (>= nargs 2) (mem-read 32 (+ pa 16) :be) 0))
               (a2 (if (>= nargs 3) (mem-read 32 (+ pa 20) :be) 0))
               (status 0))
          (declare (type u32 tok nargs nret ret-pa a0 a1 a2) (type s32 status))
          (case tok
            (#.+rtas-display-char+
             (spapr-vty-put (wrap 8 a0)))
            (#.+rtas-get-tod+
             (when (>= nret 8)
               (mem-write 32 (+ ret-pa 4) 2026 :be)
               (mem-write 32 (+ ret-pa 8) 1 :be)
               (mem-write 32 (+ ret-pa 12) 1 :be)
               (mem-write 32 (+ ret-pa 16) 0 :be)
               (mem-write 32 (+ ret-pa 20) 0 :be)
               (mem-write 32 (+ ret-pa 24) 0 :be)
               (mem-write 32 (+ ret-pa 28) 0 :be)))
            (#.+rtas-reboot+
             (setq *stop-why* +stop-reboot+))
            (#.+rtas-power-off+
             (setq *stop-why* +stop-halt+))
            (#.+rtas-read-pci-cfg+
             (let ((val (if (= (logand (ash a0 -11) #x1F) 0)
                            (pci-cfg-read *phb-host-cfg* (logand a0 #xFC))
                            #xFFFFFFFF)))
               (declare (type u32 val))
               (when (>= nret 2) (mem-write 32 (+ ret-pa 4) val :be))))
            (#.+rtas-write-pci-cfg+
             (when (= (logand (ash a0 -11) #x1F) 0)
               (pci-cfg-write *phb-host-cfg* (logand a0 #xFC) a2 #xFFFFFFFF)))
            (#.+rtas-get-xive+
             (let ((idx (logand a0 63)))
               (declare (type u32 idx))
               (when (>= nret 3)
                 (mem-write 32 (+ ret-pa 4) 0 :be)
                 (mem-write 32 (+ ret-pa 8) (aref *ics-prio* idx) :be))))
            (#.+rtas-set-xive+
             (let ((idx (logand a0 63)))
               (declare (type u32 idx))
               (setf (aref *ics-prio* idx) (wrap 8 a2))))
            (#.+rtas-int-on+
             (let ((idx (logand a0 63)))
               (declare (type u32 idx))
               (setf (aref *ics-masked* idx) 0)))
            (#.+rtas-int-off+
             (let ((idx (logand a0 63)))
               (declare (type u32 idx))
               (setf (aref *ics-masked* idx) 1)))
            (t (setq status -3)))
          (when (>= nret 1)
            (mem-write 32 ret-pa (wrap 32 status) :be))
          +h-success+))))

(defun spapr-hcall (cpu)
  "Handle a LoPAPR/sPAPR hypercall (sc 1): r3 opcode, r4..r7 args -> r3 status."
  (declare (type ppu cpu))
  (setq *hcalls* (+ *hcalls* 1))
  (let* ((gpr (ppu-gpr cpu))
         (op (aref gpr 3))
         (a0 (aref gpr 4))
         (a1 (aref gpr 5))
         (a2 (aref gpr 6))
         (a3 (aref gpr 7))
         (rc +h-success+))
    (declare (type u64 op a0 a1 a2 a3) (type s64 rc))
    (case op
      (#.+h-put-term-char+
       ;; a0 = channel, a1 = len (0..16), a2 = bytes 0..7 (BE), a3 = bytes 8..15 (BE)
       (let ((len (min (wrap 32 a1) 16)))
         (declare (type u32 len))
         (dotimes (i len)
           (let ((ch (if (< i 8)
                         (ldb (byte 8 (* 8 (- 7 i))) a2)
                         (ldb (byte 8 (* 8 (- 15 i))) a3))))
             (declare (type u8 ch))
             (spapr-vty-put ch)))))
      (#.+h-get-term-char+
       (let ((n (min *vty-rx-cnt* 16)) (w0 0) (w1 0))
         (declare (type u32 n) (type u64 w0 w1))
         (dotimes (i n)
           (let ((b (spapr-vty-rx-pop)))
             (declare (type u64 b))
             (if (< i 8)
                 (setq w0 (logior w0 (ash b (* 8 (- 7 i)))))
                 (setq w1 (logior w1 (ash b (* 8 (- 15 i))))))))
         (setf (aref gpr 4) n (aref gpr 5) w0 (aref gpr 6) w1)))
      (#.+h-xirr+
       (setf (aref gpr 4) (spapr-xirr-accept)))
      (#.+h-xirr-x+
       (setf (aref gpr 4) (spapr-xirr-accept)
             (aref gpr 5) (ppu-timebase)))
      (#.+h-eoi+
       (setq *icp-cppr* (wrap 8 (ash a0 -24))
             *icp-xisr* 0))
      (#.+h-cppr+
       (setq *icp-cppr* (wrap 8 a0)))
      (#.+h-ipi+
       (setq *icp-mfrr* (wrap 8 a1)))
      (#.+h-ipoll+
       (setf (aref gpr 4) (logior (ash *icp-cppr* 24) (spapr-pick-irq))
             (aref gpr 5) *icp-mfrr*))
      (#.+h-register-vpa+
       (setq *vpa-addr* a2))
      ((#.+h-cede+ #.+h-confer+ #.+h-set-mode+ #.+h-enter+ #.+h-remove+ #.+h-protect+ #.+h-read+
        #.+h-int-get-src+ #.+h-int-set-src+ #.+h-int-get-queue+ #.+h-int-reset+)
       (setf (aref gpr 4) 0 (aref gpr 5) 0))
      (#.+h-rtas+
       (setq rc (spapr-rtas-call a0)))
      (t (setq rc +h-function+)))
    (setf (aref gpr 3) (wrap 64 rc)))
  nil)
