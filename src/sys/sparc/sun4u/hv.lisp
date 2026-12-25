;;;; hv.lisp - Sun UltraSPARC Architecture 2005 sun4v / Niagara Hypervisor API fast traps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SUN4V-HV] (UltraSPARC Architecture 2005 / sun4v Hypervisor API):
;;;;   ta 0x80 (FAST_TRAP): %o5 = function number, %o0..%o4 = args -> %o0 status, %o1..%o3 results
;;;;     0x00 MACH_EXIT        0x01 MACH_DESC         0x02 MACH_SIR
;;;;     0x10 CPU_START        0x11 CPU_STOP          0x12 CPU_YIELD         0x13 CPU_QCONF
;;;;     0x18 CPU_MYID         0x19 CPU_STATE         0x1A CPU_SET_RTBA      0x1B CPU_GET_RTBA
;;;;     0x20 MMU_TSB_CTX0     0x21 MMU_TSB_CTXNON0   0x22 MMU_DEMAP_PAGE    0x23 MMU_DEMAP_CTX
;;;;     0x24 MMU_DEMAP_ALL    0x25 MMU_MAP_PERM_ADDR 0x26 MMU_FAULT_AREA_CONF
;;;;     0x50 TOD_GET          0x51 TOD_SET
;;;;     0x60 CONS_GETCHAR     0x61 CONS_PUTCHAR
;;;;   ta 0x81 (CPU_TICK_NPT), ta 0x82 (MMU_MAP_ADDR), ta 0x83 (MMU_UNMAP_ADDR),
;;;;   ta 0x86 (API_SET_VERSION / API_GET_VERSION).

(in-package :sys.sun4u)

;; sun4v Hypervisor status codes ([SUN4V-HV] Table 2-1)
(defconstant +hv-eok+         0)
(defconstant +hv-enocpu+      1)
(defconstant +hv-enorma+      2)
(defconstant +hv-enotfound+   3)
(defconstant +hv-enotaligned+ 4)
(defconstant +hv-einval+      5)
(defconstant +hv-ewouldblock+ 6)
(defconstant +hv-enosupported+ 7)

;; sun4v FAST_TRAP (ta 0x80) function numbers
(defconstant +hv-mach-exit+        #x00)
(defconstant +hv-mach-desc+        #x01)
(defconstant +hv-mach-sir+         #x02)
(defconstant +hv-cpu-yield+        #x12)
(defconstant +hv-cpu-myid+         #x18)
(defconstant +hv-cpu-state+        #x19)
(defconstant +hv-cpu-set-rtba+     #x1A)
(defconstant +hv-cpu-get-rtba+     #x1B)
(defconstant +hv-mmu-tsb-ctx0+     #x20)
(defconstant +hv-mmu-tsb-ctxnon0+  #x21)
(defconstant +hv-mmu-demap-page+   #x22)
(defconstant +hv-mmu-demap-ctx+    #x23)
(defconstant +hv-mmu-demap-all+    #x24)
(defconstant +hv-mmu-map-perm+     #x25)
(defconstant +hv-mmu-fault-conf+   #x26)
(defconstant +hv-tod-get+          #x50)
(defconstant +hv-tod-set+          #x51)
(defconstant +hv-cons-getchar+     #x60)
(defconstant +hv-cons-putchar+     #x61)

(declaim (type u64 *hv-rtba* *hv-fault-area* *hv-tod-epoch*)
         (type u32 *hv-api-major* *hv-api-minor*))
(defparameter *hv-rtba* 0)
(defparameter *hv-fault-area* 0)
(defparameter *hv-tod-epoch* 1767225600)
(defparameter *hv-api-major* 1)
(defparameter *hv-api-minor* 1)

(defun hv-reset ()
  (setq *hv-rtba* 0 *hv-fault-area* 0 *hv-tod-epoch* 1767225600
        *hv-api-major* 1 *hv-api-minor* 1)
  nil)

(defun hv-trap-p (trap-num)
  "Non-zero when TRAP-NUM is a sun4v Hypervisor fast trap (0x80..0x86) on a :hv model."
  (declare (type u16 trap-num))
  (with-machine-model (sun4u)
    (if (and (model-has :hv) (>= trap-num #x80) (<= trap-num #x86)) 1 0)))

(defun hv-handle-trap (cpu trap-num)
  "Handle sun4v Hypervisor fast trap TRAP-NUM (0x80..0x86) and advance PC/NPC."
  (declare (type sparc cpu) (type u16 trap-num))
  (setq *hv-calls* (+ *hv-calls* 1))
  (let ((o0 (sparc-rget cpu 8))
        (o1 (sparc-rget cpu 9))
        (o2 (sparc-rget cpu 10))
        (o5 (sparc-rget cpu 13)))
    (declare (type u64 o0 o1 o2 o5))
    (case trap-num
      (#x80
       ;; FAST_TRAP: dispatch on %o5
       (case o5
         (#.+hv-mach-exit+
          (setq *stop-why* +stop-halt+)
          (sparc-rset cpu 8 +hv-eok+))
         (#.+hv-mach-sir+
          (setq *stop-why* +stop-halt+)
          (sparc-rset cpu 8 +hv-eok+))
         (#.+hv-mach-desc+
          (sparc-rset cpu 8 +hv-eok+)
          (sparc-rset cpu 9 0))
         (#.+hv-cpu-yield+
          (sparc-rset cpu 8 +hv-eok+))
         (#.+hv-cpu-myid+
          (sparc-rset cpu 8 +hv-eok+)
          (sparc-rset cpu 9 0))
         (#.+hv-cpu-state+
          (sparc-rset cpu 8 +hv-eok+)
          (sparc-rset cpu 9 2))                         ; CPU_STATE_RUNNING = 2
         (#.+hv-cpu-set-rtba+
          (let ((prev *hv-rtba*))
            (declare (type u64 prev))
            (setq *hv-rtba* o0)
            (sparc-rset cpu 8 +hv-eok+)
            (sparc-rset cpu 9 prev)))
         (#.+hv-cpu-get-rtba+
          (sparc-rset cpu 8 +hv-eok+)
          (sparc-rset cpu 9 *hv-rtba*))
         ((#.+hv-mmu-tsb-ctx0+ #.+hv-mmu-tsb-ctxnon0+ #.+hv-mmu-demap-page+
           #.+hv-mmu-demap-ctx+ #.+hv-mmu-demap-all+ #.+hv-mmu-map-perm+)
          (sparc-rset cpu 8 +hv-eok+))
         (#.+hv-mmu-fault-conf+
          (let ((prev *hv-fault-area*))
            (declare (type u64 prev))
            (setq *hv-fault-area* o0)
            (sparc-rset cpu 8 +hv-eok+)
            (sparc-rset cpu 9 prev)))
         (#.+hv-tod-get+
          (sparc-rset cpu 8 +hv-eok+)
          (sparc-rset cpu 9 (+ *hv-tod-epoch* (floor (sun4u-clock-usec) 1000000))))
         (#.+hv-tod-set+
          (setq *hv-tod-epoch* o0)
          (sparc-rset cpu 8 +hv-eok+))
         (#.+hv-cons-getchar+
          (sparc-rset cpu 8 +hv-ewouldblock+)
          (sparc-rset cpu 9 0))
         (#.+hv-cons-putchar+
          (host-write-char (wrap 8 o0))
          (sparc-rset cpu 8 +hv-eok+))
         (t (sparc-rset cpu 8 +hv-enosupported+))))
      (#x82
       ;; MMU_MAP_ADDR: %o0=vaddr, %o1=ctx, %o2=tte, %o3=flags
       (let ((tag (logior (logand o0 #xFFFFFFFFFFFFE000) (logand o1 #x1FFF))))
         (declare (type u64 tag))
         (sparc-dtlb-insert cpu tag o2)
         (sparc-itlb-insert cpu tag o2)
         (sparc-rset cpu 8 +hv-eok+)))
      (#x83
       ;; MMU_UNMAP_ADDR
       (sparc-dtlb-demap cpu (logand o0 #xFFFFFFFFFFFFE000))
       (sparc-itlb-demap cpu (logand o0 #xFFFFFFFFFFFFE000))
       (sparc-rset cpu 8 +hv-eok+))
      (#x86
       ;; CORE_TRAP (API_SET_VERSION / API_GET_VERSION)
       (sparc-rset cpu 8 +hv-eok+)
       (sparc-rset cpu 9 *hv-api-major*)
       (sparc-rset cpu 10 *hv-api-minor*))
      (t (sparc-rset cpu 8 +hv-enosupported+))))
  ;; Clear trap and advance PC past the TA instruction
  (setf (sparc-exc cpu) 0
        (sparc-pc cpu) (sparc-npc cpu)
        (sparc-npc cpu) (wrap 64 (+ (sparc-npc cpu) 4))
        (sparc-nnpc cpu) (wrap 64 (+ (sparc-npc cpu) 4)))
  nil)
