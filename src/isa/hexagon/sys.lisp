;;;; sys.lisp - Hexagon system mode: the S and G registers, the modes, events, the TLB, interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The V73 PRM [HEXV73PRM] describes the user level only (its 8.10 gives
;;;; the cause codes); the system level here is QEMU's [QEMUHEX], read as
;;;; facts and written again: cpu.c (reset, the MMU index, the TLB fill,
;;;; BADVA), cpu_helper.c (the modes, SSR's cause), hexswi.c (event
;;;; delivery, the guest entries), hex_interrupts.c (acceptance),
;;;; op_helper.c (the S register reads and writes, ciad, siad, swi, cswi,
;;;; iassign, imask, setprio, wait), gen_tcg_sys.h (rte, crswap, the
;;;; transfers), sys_macros.h, reg_fields_def.h.inc (the fields),
;;;; hex_regs.h (the numbers), hw/hexagon/hexagon_tlb.c (the TLB entry and
;;;; its match) and hexagon_globalreg.c (the global registers' masks).
;;;;
;;;; A state is one hardware thread. sysmode 0 is the user level alone (the
;;;; tests of user code, as QEMU's linux-user): the mode is User, an
;;;; exception stops the run. sysmode 1 is the whole thread:
;;;;
;;;;   modes    Monitor when SSR.EX or not SSR.UM, else Guest when SSR.GM,
;;;;            else User. A :priv instruction outside Monitor raises 0x1B,
;;;;            a :guest one in User 0x1A.
;;;;   events   an exception sets SSR.EX and SSR.CAUSE, ELR the packet's pc
;;;;            (the next one for a trap), pc EVB + 4 * the event: reset 0,
;;;;            precise 2, TLB miss X 4, TLB miss RW 6, trap0 8, trap1 9,
;;;;            interrupt n 16 + n. One while SSR.EX is set is a double
;;;;            exception (cause 3, DIAG the first cause). In Guest or User
;;;;            mode with CCR.GTE (trap0) or CCR.GEE (the faults of causes
;;;;            0x10-0x2F) the event goes to the guest: GSR, GELR, pc GEVB
;;;;            + the offset.
;;;;   TLB      tlbn 64-bit entries (V 63, G 62, PA35 61, ASID 58-52, VPN
;;;;            51-32, X W R U 31-28, C 27-24, PPD 23-0: its lowest set bit
;;;;            the page size, 4 KB * 4^n). With SYSCFG.MMUEN an access
;;;;            matches a valid entry of the ASID (or global); none: TLB
;;;;            miss; Monitor has every permission.
;;;;   ints     IPENDAD (V81: IPEND, IAD): an interrupt pending, not
;;;;            active (IAD), not masked (IMASK), with SYSCFG.GIE, SSR.IE and
;;;;            not SSR.EX is taken at the next packet: IAD set, SSR.EX,
;;;;            cause 0xC0 + n, ELR pc, pc EVB + 4 * (16 + n). With
;;;;            SCHEDCFG.EN (S25 bit 8) only by the thread of the lowest
;;;;            priority among those that may take it: no other has a larger
;;;;            STID.PRIO (bits 23-16; QEMU's is_lowest_prio, the PRM not
;;;;            read: QEMU's rule; hex-int-lowest-p, the machine's).
;;;;   threads  MODECTL.E (bits 15-0) and .W (31-16) by HTID: wait() sets W
;;;;            and the thread stops (stop 4) until an interrupt; stop()
;;;;            clears E (stop 5). start(), resume() and nmi() of other
;;;;            threads are requests to the machine (startmask, resumemask,
;;;;            nmimask). The global registers (S16 and above) are this
;;;;            state's: a machine of several threads shares them.
;;;;
;;;;   devices  a machine's interrupt controller raises CPU interrupts by
;;;;            setting bits of *hex-irq-lines*, which the thread that steps
;;;;            next moves into IPEND (QEMU's hex_raise_interrupts: IPEND is
;;;;            global, every thread is kicked). VID, VID1 (S21, S22), TIMERLO
;;;;            and TIMERHI (S56, S57) are the machine's devices' (the L2VIC's
;;;;            and the QTimer's, hexagon_globalreg.c get_reg_value), and ciad
;;;;            ends the L2VIC's active interrupt (op_helper.c HELPER(ciad)):
;;;;            hex-dev-sreg-read, hex-dev-sreg-write and hex-dev-ciad, which
;;;;            a machine with them defines again (src/sys/adsp/dev.lisp);
;;;;            alone, the registers are plain and ciad ends nothing.
;;;;
;;;; Not described yet, refused: an interrupt QEMU delivers to the guest
;;;; through the L2VIC's VID (CCR.VV1-3), tlbpp (QEMU neither), a second
;;;; k0lock or tlblock of a lock held (another thread's wait).

(in-package :isa.hexagon)

;;; ---- numbers ---------------------------------------------------------------------------------------

(defconstant +s-sgp0+ 0)
(defconstant +s-sgp1+ 1)
(defconstant +s-stid+ 2)
(defconstant +s-elr+ 3)
(defconstant +s-badva0+ 4)
(defconstant +s-badva1+ 5)
(defconstant +s-ssr+ 6)
(defconstant +s-ccr+ 7)
(defconstant +s-htid+ 8)
(defconstant +s-badva+ 9)
(defconstant +s-imask+ 10)
(defconstant +s-gevb+ 11)
(defconstant +s-evb+ 16)
(defconstant +s-modectl+ 17)
(defconstant +s-syscfg+ 18)
(defconstant +s-ipendad+ 20)
(defconstant +s-diag+ 28)
(defconstant +s-pcyclelo+ 30)
(defconstant +s-pcyclehi+ 31)
(defconstant +s-ipend+ 101)               ; V81 and later
(defconstant +s-iad+ 102)                 ; V81 and later

(defconstant +g-gelr+ 0)
(defconstant +g-gsr+ 1)
(defconstant +g-gosp+ 2)
(defconstant +g-gbadva+ 3)

;; SSR's bits
(defconstant +ssr-um+ 16)
(defconstant +ssr-ex+ 17)
(defconstant +ssr-ie+ 18)
(defconstant +ssr-gm+ 19)
(defconstant +ssr-v0+ 20)
(defconstant +ssr-v1+ 21)
(defconstant +ssr-bvs+ 22)
(defconstant +ssr-ce+ 23)

;; the events
(defconstant +ev-precise+ 2)
(defconstant +ev-tlbmiss-x+ 4)
(defconstant +ev-tlbmiss-rw+ 6)
(defconstant +ev-trap0+ 8)
(defconstant +ev-trap1+ 9)
(defconstant +ev-fptrap+ 11)
(defconstant +ev-int0+ 16)

;; the modes (mode)
(defconstant +mode-user+ 0)
(defconstant +mode-guest+ 1)
(defconstant +mode-monitor+ 2)

;;; ---- the overrides of gen/'s semantics ----------------------------------------------------------------
;;;
;;; For the instructions whose idef text is Qualcomm's simulator (thread->
;;; ...), the semantics QEMU gives them (gen_tcg_sys.h, op_helper.c), as
;;; C trees of the f-macros below. defhex.lisp's hex-body reads them first.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *hex-sem-override* (make-hash-table :test 'equal) "an instruction's name -> its C tree")
  (defmacro defhexsem (name tree)
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (gethash ,(string-upcase (symbol-name name)) *hex-sem-override*) ',tree))))

(defhexsem J2_rte (progn (fHEX_RTE)))
(defhexsem Y2_swi (progn (fHEX_SWI RsV)))
(defhexsem Y2_cswi (progn (fHEX_CSWI RsV)))
(defhexsem Y2_ciad (progn (fHEX_CIAD RsV)))
(defhexsem Y4_siad (progn (fHEX_SIAD RsV)))
(defhexsem Y2_iassignr (progn (:= RdV (fHEX_IASSIGNR RsV))))
(defhexsem Y2_iassignw (progn (fHEX_IASSIGNW RsV)))
(defhexsem Y2_getimask (progn (:= RdV (fHEX_GETIMASK RsV))))
(defhexsem Y2_setimask (progn (fHEX_SETIMASK PtV RsV)))
(defhexsem Y2_setprio (progn (fHEX_SETPRIO PtV RsV)))
(defhexsem Y5_tlbasidi (progn (fHEX_TLBINVASID RsV)))

;;; ---- the machine's devices ---------------------------------------------------------------------------

;; the CPU interrupts a machine's devices raised since the last packet (bit n: interrupt n)
(declaim (type (unsigned-byte 32) *hex-irq-lines*))
(defparameter *hex-irq-lines* 0)

(declaim (notinline hex-dev-sreg-read hex-dev-sreg-write hex-dev-ciad hex-int-lowest-p))
;; S register N (21 VID, 22 VID1, 56 TIMERLO, 57 TIMERHI) as read, V the register's own value
(defun hex-dev-sreg-read (n v) (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) v) (ignore n)) v)
;; S register N (21 VID, 22 VID1) written V, at the commit
(defun hex-dev-sreg-write (n v) (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) v) (ignore n v)) nil)
;; ciad: the IAD bits MASK it cleared that were set
(defun hex-dev-ciad (mask) (declare (type (unsigned-byte 32) mask) (ignore mask)) nil)
;; with SCHEDCFG.EN: t when no other thread that may take interrupt N has a priority (STID.PRIO) above
;; PRIO, the running thread's (lower values are higher priorities: the lowest priority takes it;
;; [QEMUHEX] hex_interrupts.c is_lowest_prio). Alone, a state is the only thread: t
(defun hex-int-lowest-p (n prio) (declare (type (unsigned-byte 8) n prio) (ignore n prio)) t)

;;; ---- the mode, the S and G registers ----------------------------------------------------------------

(defhexfn (mode (unsigned-byte 8)) ()
  (if (= (hex-sysmode cpu) 0)
      +mode-user+
      (let ((ssr (reg s +s-ssr+)))
        (cond ((or (logbitp +ssr-ex+ ssr) (not (logbitp +ssr-um+ ssr))) +mode-monitor+)
              ((logbitp +ssr-gm+ ssr) +mode-guest+)
              (t +mode-user+)))))

;; S register N as an instruction reads it: BADVA is BADVA0 or BADVA1 by
;; SSR.BVS; V81's IPENDAD is IPEND and IAD
(defhexfn read-sreg ((n (unsigned-byte 8)))
  (let ((n (logand n 127)))
    (cond ((= n +s-badva+)
           (if (logbitp +ssr-bvs+ (reg s +s-ssr+)) (reg s +s-badva1+) (reg s +s-badva0+)))
          ((and (= n +s-ipendad+) (>= (hex-version) 81))
           (logior (logand (reg s +s-ipend+) #xFFFF) (ash (logand (reg s +s-iad+) #xFFFF) 16)))
          ((or (= n 21) (= n 22) (= n 56) (= n 57)) (hex-dev-sreg-read n (reg s n)))
          (t (reg s n)))))

;; the bits of S register N a write leaves (hexagon_globalreg.c's masks)
(defhexfn (sreg-keep (unsigned-byte 32)) ((n (unsigned-byte 8)))
  (cond ((= n +s-evb+) #xFF)
        ((= n +s-syscfg+) #x80001C00)
        ((= n 21) #xFC00FC00) ((= n 22) #xFC00FC00)                ; VID, VID1
        ((= n 23) #xFFFFFE00)                                       ; BESTWAIT
        ((= n 25) #xFFFFFEE0)                                       ; SCHEDCFG
        ((= n 33) #xE0000000)                                       ; ISDBCFG0
        ((or (= n 36) (= n 38)) 3)                                  ; BRKPTPC0/1
        ((or (= n 37) (= n 39)) #xFC007000)                         ; BRKPTCFG0/1
        ((= n 42) #xFFFFFFFE)                                       ; ISDBEN
        ((or (= n +s-modectl+) (= n +s-ipendad+) (= n 27) (= n 29) (= n 32) (= n 40)
             (= n 56) (= n 57) (= n +s-ipend+) (= n +s-iad+) (= n 103) (= n 104))
         #xFFFFFFFF)                                                ; MODECTL IPENDAD CFGBASE REV ISDBST ISDBMBXIN TIMER IPEND IAD ISDBST1/2
        (t 0)))

;; S register N <- V at the commit, as the hardware writes it (no mask)
(defhexfn ws-raw ((n (unsigned-byte 8)) v)
  (let ((n (logand n 127)))
    (setf (aref (hex-snew cpu) n) v)
    (setf (aref (hex-smask cpu) (ash n -6))
          (logior (aref (hex-smask cpu) (ash n -6)) (ash 1 (logand n 63))))
    0))

;; S register N <- V at the commit, as an instruction writes it: the immutable bits kept
(defhexfn ws ((n (unsigned-byte 8)) v)
  (let* ((n (logand n 127)) (keep (mcall sreg-keep n))
         (x (logior (logandc2 v keep) (logand (reg s n) keep))))
    (when (and (= n +s-imask+) (< (hex-version) 81))
      (setq x (logior (logand (reg s n) #xFFFF0000) (logand x #xFFFF))))
    (mcall ws-raw n x)))

;; G register N as read: G24/G25 (GPCYCLE) are PCYCLE with SSR.CE, else 0
(defhexfn read-greg ((n (unsigned-byte 8)))
  (let ((n (logand n 31)))
    (if (or (= n 24) (= n 25))
        (if (logbitp +ssr-ce+ (reg s +s-ssr+)) (reg s (+ +s-pcyclelo+ (- n 24))) 0)
        (reg g n))))

(defhexfn wg ((n (unsigned-byte 8)) v)
  (let ((n (logand n 31)))
    (setf (aref (hex-gnew cpu) n) v (hex-gmask cpu) (logior (hex-gmask cpu) (ash 1 n)))
    0))

;; the commit of the S and G logs (packet.lisp's commit)
(defhexfn commit-sys ()
  (dotimes (n 128)
    (when (logbitp (logand n 63) (aref (hex-smask cpu) (ash n -6)))
      (set-reg s n (aref (hex-snew cpu) n))
      (when (or (= n 21) (= n 22)) (hex-dev-sreg-write n (aref (hex-snew cpu) n)))))
  (dotimes (n 32)
    (when (logbitp n (hex-gmask cpu)) (set-reg g n (aref (hex-gnew cpu) n))))
  0)

;;; ---- the TLB ----------------------------------------------------------------------------------------

;; an entry's page size, as the log4 of its multiple of 4 KB: the PPD's lowest set bit (0 for none)
(defhexfn (tlb-size (unsigned-byte 8)) ((e (unsigned-byte 64)))
  (let ((f (logand (ldb (byte 24 0) e) #x3FF)) (k 0))
    (declare (type (unsigned-byte 8) k))
    (if (= f 0)
        0
        (progn (loop (when (logbitp k f) (return)) (setq k (1+ k))) k))))

;; does valid entry E match VA in ASID? (its page: VPN rounded down to the page size)
(defhexfn (tlb-hit (unsigned-byte 8)) ((e (unsigned-byte 64)) (asid (unsigned-byte 8)) (va (unsigned-byte 32)))
  (if (and (logbitp 63 e) (or (logbitp 62 e) (= (ldb (byte 7 52) e) asid)))
      (let ((bits (+ 12 (* 2 (mcall tlb-size e)))))
        (if (= (ash va (- bits)) (ash (ash (ldb (byte 20 32) e) 12) (- bits))) 1 0))
      0))

;; the physical address of VA through entry E
(defhexfn tlb-pa ((e (unsigned-byte 64)) (va (unsigned-byte 32)))
  (let* ((bits (+ 12 (* 2 (mcall tlb-size e))))
         (ppd (logior (ldb (byte 24 0) e) (ash (ldb (byte 1 61) e) 24)))
         (page (wrap 32 (ash (ash ppd -1) 12)))
         (mask (- (ash 1 bits) 1)))
    (wrap 32 (logior (logandc2 page mask) (logand va mask)))))

;; the index of the entry matching VA in ASID (or #x80000000), as tlbp
;; (hexagon_tlb.c hexagon_tlb_lookup); a second match is QEMU's imprecise
;; exception 0x44 (event 1): not described yet, refused
(defhexfn tlb-find ((asid (unsigned-byte 8)) (va (unsigned-byte 32)))
  (let ((found #x80000000))
    (dotimes (i (hex-tlbn cpu))
      (when (= (mcall tlb-hit (aref (hex-tlb cpu) i) asid va) 1)
        (if (= found #x80000000)
            (setq found i)
            (setf (hex-refused cpu) +refused-system+ (hex-exc cpu) +exc-refused+))))
    found))

;; the TLB entry that would overlap E (another valid one of its pages): its index, -1 none (as an unsigned)
(defhexfn tlb-overlap ((e (unsigned-byte 64)))
  (let ((found #xFFFFFFFF)
        (b1 (+ 12 (* 2 (mcall tlb-size e)))))
    (dotimes (i (hex-tlbn cpu))
      (let* ((f (aref (hex-tlb cpu) i))
             (b2 (+ 12 (* 2 (mcall tlb-size f))))
             (v1 (ash (ash (ldb (byte 20 32) e) (- 12 b1)) b1))
             (v2 (ash (ash (ldb (byte 20 32) f) (- 12 b2)) b2)))
        (when (and (= found #xFFFFFFFF) (logbitp 63 e) (logbitp 63 f)
                   (or (and (<= v1 v2) (< v2 (+ v1 (ash 1 b1))))
                       (and (<= v2 v1) (< v1 (+ v2 (ash 1 b2)))))
                   (or (= (ldb (byte 7 52) e) (ldb (byte 7 52) f)) (logbitp 62 e) (logbitp 62 f)))
          (setq found i))))
    found))

;; the TLB index of INDEX: masked to the next power of two, then wrapped below tlbn (fTLB_IDXMASK, fTLB_NONPOW2WRAP)
(defhexfn tlb-index (index)
  (let ((p 1))
    (loop (when (>= p (hex-tlbn cpu)) (return)) (setq p (* p 2)))
    (let ((i (logand index (1- p))))
      (if (>= i (hex-tlbn cpu)) (- i (hex-tlbn cpu)) i))))

;; a fault of the access at VA: BADVA, the slot's BADVA0/1 and SSR's V0 V1 BVS, the exception (cpu.c set_badva_regs)
(defhexfn fault ((va (unsigned-byte 32)) (access (unsigned-byte 8)) (code (unsigned-byte 16)))
  (setf (hex-exc cpu) code (hex-badva cpu) va (hex-badslot cpu) (if (= access 2) 0 (logand (hex-slot cpu) 1)))
  0)

;; VA translated for ACCESS (0 a load, 1 a store, 2 a fetch); a miss or a
;; refusal sets the exception (fault) and gives 0
(defhexfn xlate ((va (unsigned-byte 32)) (access (unsigned-byte 8)))
  (if (or (= (hex-sysmode cpu) 0) (not (logbitp 0 (reg s +s-syscfg+))))
      va
      (let ((i (mcall tlb-find (ldb (byte 7 8) (reg s +s-ssr+)) va)))
        (cond
          ((= (hex-exc cpu) +exc-refused+) 0)
          ((= i #x80000000)
            (progn
              (mcall fault va access (cond ((= access 0) +exc-tlbmiss-r+) ((= access 1) +exc-tlbmiss-w+)
                                           ((= (logand va #xFFF) 0) +exc-tlbmiss-x2+) (t +exc-tlbmiss-x+)))
              0))
          (t
            (let* ((e (aref (hex-tlb cpu) i)) (mode (mcall mode))
                   (user (= mode +mode-user+)) (u (logbitp 28 e)))
              (if (= mode +mode-monitor+)
                  (mcall tlb-pa e va)
                  (let ((code (cond ((= access 2) (cond ((and user (not u)) +exc-fetch-no-u+)
                                                        ((not (logbitp 31 e)) +exc-fetch-no-x+) (t 0)))
                                    ((= access 0) (cond ((and user (not u)) +exc-no-uread+)
                                                        ((not (logbitp 29 e)) +exc-no-read+) (t 0)))
                                    (t (cond ((and user (not u)) +exc-no-uwrite+)
                                             ((not (logbitp 30 e)) +exc-no-write+) (t 0))))))
                    (if (= code 0)
                        (mcall tlb-pa e va)
                        (progn (mcall fault va access code) 0))))))))))

;;; ---- events -------------------------------------------------------------------------------------------

;; SSR <- SSR with EX set and CAUSE
(defhexfn set-cause ((cause (unsigned-byte 8)))
  (set-reg s +s-ssr+ (logior (logandc2 (reg s +s-ssr+) #xFF) (ash 1 +ssr-ex+) cause))
  0)

;; an event taken by the guest (hexswi.c guest_event_entry): GSR, SSR.GM, GELR, pc GEVB + OFFSET
(defhexfn guest-entry ((cause (unsigned-byte 16)) (epc (unsigned-byte 32)) (offset (unsigned-byte 8))
                       (badva (unsigned-byte 8)))
  (let* ((ssr (reg s +s-ssr+)) (ccr (reg s +s-ccr+))
         (gsr (logior cause (ash (ldb (byte 1 30) ssr) 29) (ash (if (logbitp +ssr-gm+ ssr) 0 1) 31)
                      (ash (ldb (byte 1 24) ccr) 30) (ash (ldb (byte 1 15) ssr) 28))))
    (set-reg g +g-gsr+ gsr)
    (set-reg s +s-ssr+ (logior (logandc2 (logior (logandc2 ssr #xFF) cause) (ash 1 30)) (ash 1 +ssr-gm+)))
    (set-reg s +s-ccr+ (logandc2 ccr (ash 1 24)))
    (set-reg g +g-gelr+ epc)
    (when (= badva 1)
      (set-reg g +g-gbadva+ (if (logbitp +ssr-bvs+ ssr) (reg s +s-badva1+) (reg s +s-badva0+))))
    (setf (hex-pc cpu) (wrap 32 (+ (reg s +s-gevb+) offset)))
    0))

;; the pending exception (exc) delivered (hexswi.c hexagon_cpu_do_interrupt); pc is the packet's
(defhexfn deliver ()
  (let* ((code (hex-exc cpu)) (pc (hex-pc cpu)) (ssr (reg s +s-ssr+))
         (trap (or (= code +exc-trap0+) (= code +exc-trap1+)))
         (cause (if trap (logand (hex-trapno cpu) #xFF) (logand code #xFF)))
         (event (cond ((= code +exc-trap0+) +ev-trap0+) ((= code +exc-trap1+) +ev-trap1+)
                      ((= code +exc-fp+) +ev-fptrap+)
                      ((or (= code +exc-tlbmiss-x+) (= code +exc-tlbmiss-x2+)) +ev-tlbmiss-x+)
                      ((or (= code +exc-tlbmiss-r+) (= code +exc-tlbmiss-w+)) +ev-tlbmiss-rw+)
                      (t +ev-precise+)))
         (guest (or (and (>= code #x10) (<= code #x2F)) (and (>= code #x72) (<= code #x75)) (= code #x79))))
    (setf (hex-exc cpu) 0 (hex-stop cpu) 0)
    ;; the faulting address: BADVA, the slot's BADVA0/1 (the other #xBADABADA), V0 V1 BVS (cpu.c set_badva_regs)
    (when (and (not trap) (or (>= code #x60) (= code +exc-misaligned-load+) (= code +exc-misaligned-store+)
                              (and (>= code #x11) (<= code #x12)) (and (>= code #x22) (<= code #x25))))
      (let* ((mis (or (= code +exc-misaligned-load+) (= code +exc-misaligned-store+)))
             (va (if mis (hex-faddr cpu) (hex-badva cpu)))
             (slot (if mis (logand (hex-slot cpu) 1) (hex-badslot cpu))))
        (set-reg s +s-badva+ va)
        (if (= slot 0)
            (progn (set-reg s +s-badva0+ va) (set-reg s +s-badva1+ #xBADABADA)
                   (setq ssr (logandc2 (logior ssr (ash 1 +ssr-v0+)) (logior (ash 1 +ssr-v1+) (ash 1 +ssr-bvs+)))))
            (progn (set-reg s +s-badva1+ va) (set-reg s +s-badva0+ #xBADABADA)
                   (setq ssr (logandc2 (logior ssr (ash 1 +ssr-v1+) (ash 1 +ssr-bvs+)) (ash 1 +ssr-v0+)))))
        (set-reg s +s-ssr+ ssr)))
    (cond
      ;; a double exception
      ((logbitp +ssr-ex+ ssr)
       (set-reg s +s-diag+ cause)
       (mcall set-cause 3)
       (set-reg s +s-elr+ pc)
       (setf (hex-pc cpu) (logior (logand (reg s +s-evb+) #xFFFFFF00) (ash +ev-precise+ 2))))
      ;; to the guest
      ((and (/= (mcall mode) +mode-monitor+) (= event +ev-trap0+) (logbitp 25 (reg s +s-ccr+)))
       (mcall guest-entry cause (wrap 32 (+ pc 4)) (ash +ev-trap0+ 2) 0))
      ((and (/= (mcall mode) +mode-monitor+) (= event +ev-fptrap+) (logbitp 26 (reg s +s-ccr+)))
       (mcall guest-entry cause pc (ash +ev-fptrap+ 2) 0))
      ((and (/= (mcall mode) +mode-monitor+) (= event +ev-precise+) (logbitp 26 (reg s +s-ccr+))
            guest)
       (mcall guest-entry cause pc (ash +ev-precise+ 2) (if (>= code #x20) 1 0)))
      (t
       (mcall set-cause cause)
       (set-reg s +s-elr+ (wrap 32 (+ pc (if trap 4 0))))
       (setf (hex-pc cpu) (logior (logand (reg s +s-evb+) #xFFFFFF00) (ash event 2)))))
    0))

;;; ---- interrupts ---------------------------------------------------------------------------------------

(defhexfn ipend ()
  (if (>= (hex-version) 81) (reg s +s-ipend+) (ldb (byte 16 0) (reg s +s-ipendad+))))
(defhexfn iad ()
  (if (>= (hex-version) 81) (reg s +s-iad+) (ldb (byte 16 16) (reg s +s-ipendad+))))
(defhexfn set-ipend (v)
  (if (>= (hex-version) 81)
      (set-reg s +s-ipend+ v)
      (set-reg s +s-ipendad+ (logior (logand (reg s +s-ipendad+) #xFFFF0000) (logand v #xFFFF))))
  0)
(defhexfn set-iad (v)
  (if (>= (hex-version) 81)
      (set-reg s +s-iad+ v)
      (set-reg s +s-ipendad+ (logior (logand (reg s +s-ipendad+) #xFFFF) (ash (logand v #xFFFF) 16))))
  0)

;; the machine raises interrupts MASK (IPEND); the thread takes one at its next step
(defhexfn raise-irq (mask)
  (mcall set-ipend (logior (mcall ipend) mask))
  0)

;; take the first pending interrupt this thread may (hex_check_interrupts); 1 if taken
(defhexfn (check-int (unsigned-byte 8)) ()
  ;; the devices' lines first (hex_raise_interrupts)
  (unless (= *hex-irq-lines* 0)
    (mcall set-ipend (logior (mcall ipend) *hex-irq-lines*))
    (setq *hex-irq-lines* 0))
  (let* ((ssr (reg s +s-ssr+)) (pend (logandc2 (mcall ipend) (mcall iad))) (taken 0))
    (declare (type (unsigned-byte 8) taken))
    (when (and (/= pend 0) (logbitp 4 (reg s +s-syscfg+)) (logbitp +ssr-ie+ ssr) (not (logbitp +ssr-ex+ ssr)))
      (dotimes (n 32)
        (when (and (= taken 0) (logbitp n pend) (not (logbitp n (reg s +s-imask+)))
                   ;; SCHEDCFG.EN: only the thread of the lowest priority
                   (or (not (logbitp 8 (reg s 25))) (hex-int-lowest-p n (ldb (byte 8 16) (reg s +s-stid+)))))
          (setq taken 1)
          (let ((ccr (reg s +s-ccr+)))
            (when (and (logbitp 24 ccr)
                       (or (and (= n 3) (logbitp 29 ccr)) (and (= n 4) (logbitp 30 ccr)) (and (= n 5) (logbitp 31 ccr))))
              ;; to the guest through the L2VIC's VID: not described yet
              (setf (hex-refused cpu) +refused-system+ (hex-exc cpu) +exc-refused+ (hex-stop cpu) 3)
              (return-from hex-sem 0)))
          (mcall set-ipend (logandc2 (mcall ipend) (ash 1 n)))
          (mcall set-iad (logior (mcall iad) (ash 1 n)))
          ;; out of wait mode
          (let ((t-bit (ash 1 (+ 16 (logand (reg s +s-htid+) 15)))))
            (set-reg s +s-modectl+ (logandc2 (reg s +s-modectl+) t-bit)))
          (mcall set-cause (+ #xC0 n))
          (set-reg s +s-elr+ (hex-pc cpu))
          (setf (hex-pc cpu) (logior (logand (reg s +s-evb+) #xFFFFFF00) (ash (+ +ev-int0+ n) 2))))))
    taken))

;; a thread's reset (cpu.c hexagon_cpu_reset_hold): SSR EX with cause 0, MODECTL thread 0 on, pc EVB
(defhexfn reset-sys ((htid (unsigned-byte 8)) (evb (unsigned-byte 32)))
  (dotimes (n 128) (set-reg s n 0))
  (dotimes (n 32) (set-reg g n 0))
  (set-reg s +s-htid+ htid)
  (set-reg s +s-evb+ evb)
  (set-reg s +s-modectl+ 1)
  (set-reg s +s-ssr+ (ash 1 +ssr-ex+))
  (setf (hex-sysmode cpu) 1 (hex-pc cpu) evb)
  0)

;;; ---- the f-macros of the system instructions ------------------------------------------------------------

;; the thread's number
(defcprim fGET_TNUM () (values `(logand (reg s +s-htid+) 31) :u32))
;; ISDBST's debug-mode bit of thread T (V81: ISDBST2's bits 31-16)
(defcprim fIN_DEBUG_MODE (tn)
  (values `(if (>= (hex-version) 81)
               (if (logbitp (+ 16 ,(cs-expr tn)) (reg s 104)) 1 0)
               (if (logbitp (+ 8 ,(cs-expr tn)) (reg s 32)) 1 0))
          :u32))
(defcprim fIN_DEBUG_MODE_NO_ISDB (tn) (declare (ignore tn)) (values 0 :u32))
(defcprim fIN_DEBUG_MODE_WARN (tn) (declare (ignore tn)) (values 0 :void))

;; wait: W set (MODECTL bits 31-16), the thread stops after the packet
(defcprim fSET_WAIT_MODE (tn)
  (values `(progn (mcall ws-raw +s-modectl+ (logior (reg s +s-modectl+) (ash 1 (+ 16 ,(cs-expr tn)))))
                  (setf (hex-stop cpu) 4) 0)
          :void))
;; stop: E cleared (MODECTL bits 15-0)
(defcprim fCLEAR_RUN_MODE (tn)
  (values `(progn (mcall ws-raw +s-modectl+ (logandc2 (reg s +s-modectl+) (ash 1 ,(cs-expr tn))))
                  (setf (hex-stop cpu) 5) 0)
          :void))
(defcprim fSTART (m) (values `(progn (setf (hex-startmask cpu) (logior (hex-startmask cpu) (wrap 32 ,(cs-expr m)))) 0) :void))
(defcprim fRESUME (m) (values `(progn (setf (hex-resumemask cpu) (logior (hex-resumemask cpu) (wrap 32 ,(cs-expr m)))) 0) :void))
(defcprim fDO_NMI (m) (values `(progn (setf (hex-nmimask cpu) (logior (hex-nmimask cpu) (wrap 32 ,(cs-expr m)))) 0) :void))

;; rte: SSR.EX and SSR.CFI cleared, pc ELR (gen_tcg_sys.h)
(defcprim fHEX_RTE ()
  (values `(progn (mcall ws +s-ssr+ (logandc2 (reg s +s-ssr+) (logior (ash 1 +ssr-ex+) (ash 1 15))))
                  (hex-branch (reg s +s-elr+)) 0)
          :void))
(defcprim fREAD_ELR () (values `(reg s +s-elr+) :u32))
(defcprim fCLEAR_RTE_EX ()
  (values `(progn (mcall ws +s-ssr+ (logandc2 (reg s +s-ssr+) (ash 1 +ssr-ex+))) 0) :void))

;; crswap's SGP0, SGP1 and the pair
(defcprim READ_SGP0 () (values `(sext 32 (reg s +s-sgp0+)) :s32))
(defcprim READ_SGP1 () (values `(sext 32 (reg s +s-sgp1+)) :s32))
(defcprim READ_SGP10 () (values `(sext 64 (logior (ash (reg s +s-sgp1+) 32) (reg s +s-sgp0+))) :s64))
(defcprim WRITE_SGP0 (v) (values `(progn (mcall ws +s-sgp0+ (wrap 32 ,(cs-expr v))) 0) :void))
(defcprim WRITE_SGP1 (v) (values `(progn (mcall ws +s-sgp1+ (wrap 32 ,(cs-expr v))) 0) :void))
(defcprim WRITE_SGP10 (v)
  (let ((g (gensym "V")))
    (values `(let ((,g (wrap 64 ,(cs-expr v))))
               (mcall ws +s-sgp0+ (ldb (byte 32 0) ,g)) (mcall ws +s-sgp1+ (ldb (byte 32 32) ,g)) 0)
            :void)))

;; interrupts: swi raises, cswi clears IPEND; ciad clears, siad sets IAD
(defcprim fHEX_SWI (m) (values `(progn (mcall raise-irq (wrap 32 ,(cs-expr m))) 0) :void))
(defcprim fHEX_CSWI (m) (values `(progn (mcall set-ipend (logandc2 (mcall ipend) (wrap 32 ,(cs-expr m)))) 0) :void))
(defcprim fHEX_CIAD (m)
  (let ((g (gensym "M")))
    (values `(let ((,g (logand (mcall iad) (wrap 32 ,(cs-expr m)))))
               (mcall set-iad (logandc2 (mcall iad) ,g))
               ;; only an interrupt taken, or set by siad, ends the L2VIC's (op_helper.c)
               (hex-dev-ciad ,g)
               0)
            :void)))
(defcprim fHEX_SIAD (m) (values `(progn (mcall set-iad (logior (mcall iad) (wrap 32 ,(cs-expr m)))) 0) :void))
;; iassignw: IMASK's bit Rs[20:16] <- Rs[thread]; iassignr: that bit of each thread's IMASK
(defcprim fHEX_IASSIGNW (v)
  (let ((g (gensym "V")))
    (values `(let ((,g (wrap 32 ,(cs-expr v))))
               (mcall ws +s-imask+ (dpb (ldb (byte 1 (logand (reg s +s-htid+) 31)) ,g) (byte 1 (ldb (byte 5 16) ,g))
                                        (reg s +s-imask+)))
               0)
            :void)))
(defcprim fHEX_IASSIGNR (v)
  (values `(sext 32 (ash (ldb (byte 1 (ldb (byte 5 16) (wrap 32 ,(cs-expr v)))) (reg s +s-imask+))
                         (logand (reg s +s-htid+) 31)))
          :s32))
;; getimask, setimask, setprio of a thread: this one's (a machine of threads: its own)
(defcprim fHEX_GETIMASK (tn)
  (values `(if (= (wrap 32 ,(cs-expr tn)) (reg s +s-htid+)) (sext 32 (reg s +s-imask+)) 0) :s32))
(defcprim fHEX_SETIMASK (tn v)
  (values `(if (= (wrap 32 ,(cs-expr tn)) (reg s +s-htid+))
               (progn (mcall ws +s-imask+ (wrap 32 ,(cs-expr v))) 0)
               (progn (setf (hex-refused cpu) +refused-system+) (raise :not-described)))
          :void))
(defcprim fHEX_SETPRIO (tn v)
  (values `(if (= (wrap 32 ,(cs-expr tn)) (reg s +s-htid+))
               (progn (mcall ws +s-stid+ (dpb (wrap 8 ,(cs-expr v)) (byte 8 16) (reg s +s-stid+))) 0)
               (progn (setf (hex-refused cpu) +refused-system+) (raise :not-described)))
          :void))

;; the TLB
(defcprim fTLBW (index value)
  (values `(progn (setf (aref (hex-tlb cpu) (mcall tlb-index (wrap 32 ,(cs-expr index)))) (wrap 64 ,(cs-expr value))) 0)
          :void))
(defcprim fTLBR (index) (values `(sext 64 (aref (hex-tlb cpu) (mcall tlb-index (wrap 32 ,(cs-expr index))))) :s64))
;; tlbp(Rs): Rs is TLBHI, the ASID in bits 26-20 and the VPN in 19-0 (sys_macros.h fTLBP)
(defcprim fTLBP (hi)
  (let ((g (gensym "H")))
    (values `(let ((,g (wrap 32 ,(cs-expr hi))))
               (sext 32 (mcall tlb-find (ldb (byte 7 20) ,g) (wrap 32 (ash ,g 12)))))
            :s32)))
(defcprim fTLB_ENTRY_OVERLAP (e) (values `(if (= (mcall tlb-overlap (wrap 64 ,(cs-expr e))) #xFFFFFFFF) 0 1) :u32))
(defcprim fTLB_ENTRY_OVERLAP_IDX (e) (values `(sext 32 (mcall tlb-overlap (wrap 64 ,(cs-expr e)))) :s32))
(defcprim fHEX_TLBINVASID (v)
  (let ((g (gensym "A")))
    (values `(let ((,g (ldb (byte 7 20) (wrap 32 ,(cs-expr v)))))
               (dotimes (i (hex-tlbn cpu))
                 (let ((e (aref (hex-tlb cpu) i)))
                   (when (and (logbitp 63 e) (not (logbitp 62 e)) (= (ldb (byte 7 52) e) ,g))
                     (setf (aref (hex-tlb cpu) i) (logandc2 e (ash 1 63))))))
               0)
            :void)))
(defcprim fTLBPP (v) (declare (ignore v))
  (values `(progn (setf (hex-refused cpu) +refused-system+) (raise :not-described) 0) :s32))
;; the locks of one thread: SYSCFG.TLBLOCK (11), .K0LOCK (12); held already: another thread's wait, refused
(defcprim fSET_TLB_LOCK ()
  (values `(if (logbitp 11 (reg s +s-syscfg+))
               (progn (setf (hex-refused cpu) +refused-system+) (raise :not-described))
               (progn (mcall ws-raw +s-syscfg+ (logior (reg s +s-syscfg+) (ash 1 11))) 0))
          :void))
(defcprim fCLEAR_TLB_LOCK () (values `(progn (mcall ws-raw +s-syscfg+ (logandc2 (reg s +s-syscfg+) (ash 1 11))) 0) :void))
(defcprim fSET_K0_LOCK ()
  (values `(if (logbitp 12 (reg s +s-syscfg+))
               (progn (setf (hex-refused cpu) +refused-system+) (raise :not-described))
               (progn (mcall ws-raw +s-syscfg+ (logior (reg s +s-syscfg+) (ash 1 12))) 0))
          :void))
(defcprim fCLEAR_K0_LOCK () (values `(progn (mcall ws-raw +s-syscfg+ (logandc2 (reg s +s-syscfg+) (ash 1 12))) 0) :void))

;; the physical load of memw_phys: (Rs & 0x7FF) + (Rt << 11), no translation
(defcprim fLOAD_PHYS (num size sign rs rt dst)
  (declare (ignore num size sign))
  (multiple-value-bind (place pt) (cs-place dst)
    (values `(setf ,place ,(ct-conv :u32 pt `(mem 32 (wrap 32 (+ (logand ,(cs-expr rs) #x7FF) (ash (wrap 32 ,(cs-expr rt)) 11))))))
            :void)))

;; the cache tags and data: read as 0, written to nothing (QEMU's sys_macros.h)
(defcprim fICTAGR (rs rd rd2) (declare (ignore rs rd2))
  (multiple-value-bind (place pt) (cs-place rd) (values `(setf ,place ,(ct-conv :u32 pt 0)) :void)))
(defcprim fICDATAR (rs rd) (declare (ignore rs))
  (multiple-value-bind (place pt) (cs-place rd) (values `(setf ,place ,(ct-conv :u32 pt 0)) :void)))
(defcprim fDCTAGR (rs rd rd2) (declare (ignore rs rd2))
  (multiple-value-bind (place pt) (cs-place rd) (values `(setf ,place ,(ct-conv :u32 pt 0)) :void)))
(defcprim fL2TAGR (rs rd rd2) (declare (ignore rs rd2))
  (multiple-value-bind (place pt) (cs-place rd) (values `(setf ,place ,(ct-conv :u32 pt 0)) :void)))
(defcprim fL2LOCKA (ea pd pdn) (declare (ignore ea pdn))
  (multiple-value-bind (place pt) (cs-place pd) (values `(setf ,place ,(ct-conv :u32 pt 255)) :void)))
(defnothing fICTAGW fICDATAW fICINVIDX fICKILL fDCKILL fDCCLEANIDX fDCCLEANINVIDX fDCINVIDX fDCTAGW
  fL2KILL fL2TAGW fL2CLEANINVIDX fL2CLEANIDX fL2INVIDX fL2UNLOCKA fL2UNLOCK fL2CLEAN fL2CLEANINV
  fL2CLEANPA fL2CLEANINVPA MARK_LATE_PRED_WRITE)
;; trap1's virtual instructions in Guest mode with CCR.GRE (sys_macros.h): 1 vmrte, 3 setie, 4 getie, 6 spswap
(defcprim fTRAP1_VIRTINSN (imm)
  (let ((g (gensym "I")))
    (values `(let ((,g (wrap 32 ,(cs-expr imm))))
               (if (and (= (mcall mode) +mode-guest+) (logbitp 27 (reg s +s-ccr+))
                        (or (= ,g 1) (= ,g 3) (= ,g 4) (= ,g 6)))
                   1 0))
            :u32)))
(defcprim fVIRTINSN_RTE (imm reg)
  (declare (ignore imm reg))
  (values `(let ((gsr (reg g +g-gsr+)) (ssr (reg s +s-ssr+)))
             (mcall ws +s-ssr+ (dpb (ldb (byte 1 29) gsr) (byte 1 30) (dpb (if (logbitp 31 gsr) 0 1) (byte 1 +ssr-gm+) ssr)))
             (mcall ws +s-ccr+ (dpb (ldb (byte 1 30) gsr) (byte 1 24) (reg s +s-ccr+)))
             (mcall wg +g-gsr+ (logandc2 gsr (ash 1 28)))
             (hex-branch (logandc2 (reg g +g-gelr+) 3))
             0)
          :void))
(defcprim fVIRTINSN_SETIE (imm reg)
  (declare (ignore imm))
  (multiple-value-bind (place pt) (cs-place reg)
    (values `(let ((old (ldb (byte 1 24) (reg s +s-ccr+))))
               (mcall ws +s-ccr+ (dpb (logand ,place 1) (byte 1 24) (reg s +s-ccr+)))
               (setf ,place ,(ct-conv :u32 pt 'old)))
            :void)))
(defcprim fVIRTINSN_GETIE (imm reg)
  (declare (ignore imm))
  (multiple-value-bind (place pt) (cs-place reg)
    (values `(setf ,place ,(ct-conv :u32 pt '(ldb (byte 1 24) (reg s +s-ccr+)))) :void)))
(defcprim fVIRTINSN_SPSWAP (imm reg)
  (declare (ignore imm))
  (multiple-value-bind (place pt) (cs-place reg)
    (values `(when (logbitp 31 (reg g +g-gsr+))
               (let ((tmp ,place))
                 (setf ,place ,(ct-conv :u32 pt '(reg g +g-gosp+)))
                 (mcall wg +g-gosp+ (wrap 32 tmp))))
            :void)))

;;; ---- several threads ---------------------------------------------------------------------------------
;;;
;;; A machine runs each hardware thread as a state of its own, one after
;;; another. S0-S15 are the thread's, S16-S127 the core's ([QEMUHEX]
;;; hex_regs.h HEX_SREG_GLB_START, hw/hexagon/hexagon_globalreg.c), and so is
;;; the TLB (hexagon_tlb.c): the machine copies them from the thread that ran
;;; last to the one that runs next.

(defun hex-share-globals (from to)
  "the core's registers (S16-S127) and TLB of thread FROM -> thread TO"
  (declare (type hexagon from to))
  (dotimes (j 112) (setf (aref (hex-s to) (+ j 16)) (aref (hex-s from) (+ j 16))))
  (dotimes (i 256) (setf (aref (hex-tlb to) i) (aref (hex-tlb from) i)))
  0)
