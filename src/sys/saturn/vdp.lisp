;;;; vdp.lisp - Saturn VDP1 (command processor & sprite/polygon framebuffer) and VDP2 (CRAM, NBG0, compositor).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u32 *screen-w* *screen-h* *vdp1-cmds-run* *vdp1-swaps*)
         (type u16 *vdp1-exec-tvmr*)
         (type u8 *vdp1-fbcr-written* *vdp1-erase-pending*)
         (type (signed-byte 32) *vdp1-local-x* *vdp1-local-y* *vdp1-clip-x2* *vdp1-clip-y2*
               *vdp1-uclip-x0* *vdp1-uclip-y0* *vdp1-uclip-x1* *vdp1-uclip-y1*)
         (type (simple-array (unsigned-byte 16) (256)) *vdp2-regs*))

(defparameter *screen-w* 320)
(defparameter *screen-h* 224)
(defparameter *vdp1-cmds-run* 0)
(defparameter *vdp1-swaps* 0)
(defparameter *vdp1-exec-tvmr* 0)
(defparameter *vdp1-fbcr-written* 0)
(defparameter *vdp1-erase-pending* 1)

(defparameter *vdp1-local-x* 0)
(defparameter *vdp1-local-y* 0)
(defparameter *vdp1-clip-x2* 319)
(defparameter *vdp1-clip-y2* 223)
(defparameter *vdp1-uclip-x0* 0)
(defparameter *vdp1-uclip-y0* 0)
(defparameter *vdp1-uclip-x1* 319)
(defparameter *vdp1-uclip-y1* 223)

(defparameter *vdp2-regs* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))

;; VDP1's registers (05D00000h): FBCR arms manual swap/erase, PTMR=01 plots immediately (10 plots on swap), ENDR sets EDSR.CEF
(defdevice vdp1 :size #x20 :width 16)
(defdevreg vdp1 tvmr #x00 :var *vdp1-tvmr*)
(defdevreg vdp1 fbcr #x02 :var *vdp1-fbcr*
  :write ((when (logbitp 1 v) (setq *vdp1-fbcr-written* 1))))
(defdevreg vdp1 ptmr #x04 :var *vdp1-ptmr* :write ((when (= (logand v 3) 1) (vdp1-exec))))
(defdevreg vdp1 ewdr #x06 :var *vdp1-ewdr*)
(defdevreg vdp1 ewlr #x08 :var *vdp1-ewlr*)
(defdevreg vdp1 ewrr #x0A :var *vdp1-ewrr* :reset #x50DF)
(defdevreg vdp1 endr #x0C :access :wo
  :write ((saturn-vdp-sync-all)
          (setq *vdp1-edsr* (logior *vdp1-edsr* 2))))
(defdevreg vdp1 edsr #x10 :var *vdp1-edsr* :access :ro :slot t
  :read (progn (saturn-vdp-sync-all) *vdp1-edsr*))
(defdevreg vdp1 lopr #x12 :var *vdp1-lopr* :access :ro :slot t
  :read (progn (saturn-vdp-sync-all) *vdp1-lopr*))
(defdevreg vdp1 copr #x14 :var *vdp1-copr* :access :ro :slot t
  :read (progn (saturn-vdp-sync-all) *vdp1-copr*))
(defdevreg vdp1 modr #x16 :access :ro
  :read (logior #x1000 (ash (logand *vdp1-ptmr* 2) 7)
                (ash (logand *vdp1-fbcr* #x1E) 3) (logand *vdp1-tvmr* #x0F))) ; VDP1 rev 1 + PTM1/FBCR/TVMR mirror
(define-device-access vdp1 :read vdp1-read16 :write vdp1-write16)

;; VDP2's registers (05F80000h): all 256 words are kept in *VDP2-REGS*; the ones below do more than that
(defdevice vdp2 :size #x200 :width 16
  :rest (aref *vdp2-regs* (logand (ash off -1) 255))
  :rest-write ((setf (aref *vdp2-regs* (logand (ash off -1) 255)) v)))
(defdevreg vdp2 tvmd #x000 :var *vdp2-tvmd*
  :read (aref *vdp2-regs* 0)
  :write ((setf (aref *vdp2-regs* 0) v)
          (setq *screen-w* (case (logand v 7) (1 352) (2 640) (3 704) (t 320))
                *screen-h* (if (/= (logand v #x10) 0) 240 224))))
;; TVSTAT and VCNT read the scan; a write is kept in the array, where no read sees it
(defdevreg vdp2 tvstat #x004 :access :ro :read (if (>= *scanline* +vblank-start+) #x0008 #x0000))
(defdevreg vdp2 tvstat-kept #x004 :access :wo :place (aref *vdp2-regs* 2))
(defdevreg vdp2 vcnt #x00A :access :ro :read (wrap 16 *scanline*))
(defdevreg vdp2 vcnt-kept #x00A :access :wo :place (aref *vdp2-regs* 5))
(define-device-access vdp2 :read vdp2-read16 :write vdp2-write16)

(defun vdp-reset ()
  (saturn-vdp-sync-all)
  (setq *screen-w* 320 *screen-h* 224 *vdp1-cmds-run* 0 *vdp1-swaps* 0 *vdp1-exec-tvmr* 0
        *vdp1-fbcr-written* 0 *vdp1-erase-pending* 1
        *vdp1-local-x* 0 *vdp1-local-y* 0 *vdp1-clip-x2* 319 *vdp1-clip-y2* 223
        *vdp1-uclip-x0* 0 *vdp1-uclip-y0* 0 *vdp1-uclip-x1* 319 *vdp1-uclip-y1* 223)
  (guest-zero +vdp1-fb+ #x40000)
  (guest-zero +vdp1-fb-disp+ #x40000)
  (vdp1-registers-reset)
  (vdp2-registers-reset)
  (dotimes (i 256) (setf (aref *vdp2-regs* i) 0))
  nil)

(defun bgr555-to-rgb888 (c)
  "Convert Saturn 15-bit BGR555 colour to 24-bit #x00RRGGBB."
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 0) c))
         (g5 (ldb (byte 5 5) c))
         (b5 (ldb (byte 5 10) c))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g5 b5 r g b))
    (logior (ash r 16) (ash g 8) b)))

;;; what a command draws is VDP1-SETUP, VDP1-ROW and VDP1-PIXEL's (src/isa/satvdp/vdp1.lisp)
(declaim (type vdp1 *vdp1*))
(defparameter *vdp1* (make-vdp1))

(defun vdp1-now ()
  "the drawing with the local coordinates, clip rectangles and TVMR that the command table and registers have set so far"
  (declare (values vdp1))
  (setf (vdp1-local-x *vdp1*) (wrap 32 *vdp1-local-x*) (vdp1-local-y *vdp1*) (wrap 32 *vdp1-local-y*)
        (vdp1-clip-x *vdp1*) (wrap 32 *vdp1-clip-x2*) (vdp1-clip-y *vdp1*) (wrap 32 *vdp1-clip-y2*)
        (vdp1-uclip-x0 *vdp1*) (wrap 32 *vdp1-uclip-x0*) (vdp1-uclip-y0 *vdp1*) (wrap 32 *vdp1-uclip-y0*)
        (vdp1-uclip-x1 *vdp1*) (wrap 32 *vdp1-uclip-x1*) (vdp1-uclip-y1 *vdp1*) (wrap 32 *vdp1-uclip-y1*)
        (vdp1-tvmr *vdp1*) *vdp1-exec-tvmr*)
  *vdp1*)

;;; VDP1's command table: 16 words a command, CMDCTRL first (bit 15 ends the table, bits 14-12 JP[2:0]),
;;; then CMDLINK, CMDPMOD, CMDCOLR, CMDSRCA, CMDSIZE and the corners
(defcommands vdp1-table :width 16 :with ((a u32)) :items ((k) (mem-read 16 (+ a (* 2 k))))
  :doc "VDP1's drawing commands, one by CMDCTRL's low four bits")

(definsn vdp1-table normal-sprite "------------0000"
  (:doc "0h: a normal sprite, drawn by VDP1's rules (DIR/SPD/User Clip aware)")
  (vdp1-normal-sprite (vdp1-now) a))
(definsn vdp1-table scaled-sprite "------------0001"
  (:doc "1h: a scaled sprite with ZP[3:0] zoom point")
  (vdp1-scaled-sprite (vdp1-now) a))
(definsn vdp1-table distorted-sprite "------------001-"
  (:doc "2h, 3h: a distorted textured quad")
  (vdp1-distorted-sprite (vdp1-now) a))
(definsn vdp1-table polygon "------------0100"
  (:doc "4h: a filled polygon, drawn by VDP1's rules (quad & User Clip aware)")
  (vdp1-quad-polygon (vdp1-now) a))
(definsn vdp1-table polyline "------------0101"
  (:doc "5h: a 4-edge polyline")
  (vdp1-polyline (vdp1-now) a))
(definsn vdp1-table line "------------0110"
  (:doc "6h: a single line A->B")
  (vdp1-line (vdp1-now) a))
(definsn vdp1-table polyline-alias "------------0111"
  (:doc "7h: polyline alias")
  (vdp1-polyline (vdp1-now) a))
(definsn vdp1-table user-clip "------------1000" (:doc "8h: user clipping box (XA,YA)-(XC,YC)")
  (setq *vdp1-uclip-x0* (max 0 (min 1023 (sext 13 (logand (item 6) #x1FFF))))
        *vdp1-uclip-y0* (max 0 (min 511 (sext 13 (logand (item 7) #x1FFF))))
        *vdp1-uclip-x1* (max 0 (min 1023 (sext 13 (logand (item 10) #x1FFF))))
        *vdp1-uclip-y1* (max 0 (min 511 (sext 13 (logand (item 11) #x1FFF))))))
(definsn vdp1-table sys-clip "------------1001" (:doc "9h: system clipping far corner (0,0)-(XC,YC)")
  (setq *vdp1-clip-x2* (min 1023 (sext 13 (logand (item 10) #x1FFF)))
        *vdp1-clip-y2* (min 511 (sext 13 (logand (item 11) #x1FFF)))))
(definsn vdp1-table local-coordinate "------------1010" (:doc "Ah: the origin of what follows, words 6 and 7")
  (setq *vdp1-local-x* (sext 13 (logand (item 6) #x1FFF))
        *vdp1-local-y* (sext 13 (logand (item 7) #x1FFF))))
(define-commands vdp1-table :run vdp1-command)

(defun vdp1-fb-swap-banks ()
  "Swap the 256 KiB VDP1 Draw (+vdp1-fb+) and Display (+vdp1-fb-disp+) framebuffers."
  (dotimes (i 32768)
    (let* ((off (ash i 3))
           (a (mem-read 64 (+ +vdp1-fb+ off)))
           (b (mem-read 64 (+ +vdp1-fb-disp+ off))))
      (declare (type u32 off) (type u64 a b))
      (mem-write 64 (+ +vdp1-fb+ off) b)
      (mem-write 64 (+ +vdp1-fb-disp+ off) a)))
  nil)

(defun vdp1-exec-body (tvmr)
  "Worker/inline body: execute VDP1 command table starting at VRAM offset 0 into Draw FB with latched TVMR."
  (declare (type u16 tvmr))
  (setq *vdp1-exec-tvmr* tvmr
        *vdp1-edsr* (logand *vdp1-edsr* #xFFFD))
  (let ((off 0) (steps 0) (ret-off 0) (ret-valid 0))
    (declare (type u32 off steps ret-off) (type u8 ret-valid))
    (loop while (< steps 4096) do
      (let* ((a (+ +vdp1-vram+ (logand off #x7FFE0)))
             (ctrl (mem-read 16 a))
             (link (mem-read 16 (+ a 2)))
             (jp   (logand (ash ctrl -12) 7))
             (mode (logand jp 3))
             (skip (logbitp 2 jp)))
        (declare (type u32 a) (type u16 ctrl link jp mode))
        (setq *vdp1-lopr* *vdp1-copr*
              *vdp1-copr* (wrap 16 (ash (logand off #x7FFE0) -3)))
        (when (logbitp 15 ctrl) (return))
        (unless skip
          (when (>= (logand ctrl #xF) #xC) (return))
          (setq *vdp1-cmds-run* (+ *vdp1-cmds-run* 1))
          (vdp1-command a))
        (let ((next-off (logand (+ off 32) #x7FFE0)))
          (declare (type u32 next-off))
          (cond
            ((= mode 0) (setq off next-off))
            ((= mode 1) (setq off (logand (* link 8) #x7FFE0)))
            ((= mode 2) ; Call (single-level return register)
             (when (= ret-valid 0) (setq ret-off next-off ret-valid 1))
             (setq off (logand (* link 8) #x7FFE0)))
            (t          ; Return
             (if (= ret-valid 1)
                 (setq off ret-off ret-valid 0)
                 (setq off next-off)))))
        (setq steps (+ steps 1)))))
  (setq *vdp1-edsr* (logior *vdp1-edsr* 2))
  nil)

(defun vdp1-erase-body (packed)
  "Worker/inline body: erase Display FB rectangle from packed (ewlr | ewrr<<16 | ewdr<<32 | tvmr<<48)."
  (declare (type u64 packed))
  (let ((ewlr (wrap 16 (logand packed #xFFFF)))
        (ewrr (wrap 16 (logand (ash packed -16) #xFFFF)))
        (ewdr (wrap 16 (logand (ash packed -32) #xFFFF)))
        (tvmr (wrap 16 (logand (ash packed -48) #xFFFF))))
    (declare (type u16 ewlr ewrr ewdr tvmr))
    (vdp1-erase-rect-at *vdp1* +vdp1-fb-disp+ ewlr ewrr ewdr tvmr))
  nil)

(defun vdp1-swap-body (auto-exec tvmr)
  "Worker/inline body: swap Draw/Display FB banks, shift EDSR.CEF->BEF, latch LOPR, and optionally auto-plot."
  (declare (type u8 auto-exec) (type u16 tvmr))
  (vdp1-fb-swap-banks)
  (setq *vdp1-swaps* (+ *vdp1-swaps* 1)
        *vdp1-edsr* (wrap 16 (ash (logand *vdp1-edsr* 2) -1))
        *vdp1-lopr* *vdp1-copr*)
  (when (= auto-exec 1)
    (vdp1-exec-body tvmr))
  nil)

(defun saturn-vdp-step (op arg)
  "SATURN-VDP :STREAM unit item body: dispatch VDP1 draw, erase, or swap on the unit's thread."
  (declare (type u64 op arg))
  (case (wrap 32 op)
    (0 (vdp1-exec-body (wrap 16 arg)))
    (1 (vdp1-erase-body arg))
    (2 (vdp1-swap-body 0 0))
    (3 (vdp1-swap-body 1 (wrap 16 arg))))
  nil)

(defun vdp1-vblank-in ()
  "Run VDP1 active-display or VBlank (TVMR.VBE) erase on the Display buffer after VDP2 scanout [YMIR], [MEDNAFEN-SS]."
  (when (or (logbitp 3 *vdp1-tvmr*) (= *vdp1-erase-pending* 1))
    (setq *vdp1-erase-pending* 0)
    (let ((packed (logior (the u64 *vdp1-ewlr*)
                          (ash (the u64 *vdp1-ewrr*) 16)
                          (ash (the u64 *vdp1-ewdr*) 32)
                          (ash (the u64 *vdp1-tvmr*) 48))))
      (declare (type u64 packed))
      (when (saturn-vdp-threaded-p)
        (setq *vdp-async-dirty* (logior *vdp-async-dirty* 2)))
      (saturn-vdp-push +vdp-op-erase+ packed)))
  nil)

(defun vdp1-vblank-out ()
  "Evaluate FBCR FCM/FCT at VBlank-out: swap Draw/Display buffers, shift EDSR.CEF->BEF, latch LOPR, and auto-plot on PTMR=2 [YMIR], [MEDNAFEN-SS], [LIBYAUL]."
  (let ((fcm (logbitp 1 *vdp1-fbcr*))
        (fct (logbitp 0 *vdp1-fbcr*))
        (do-swap 0))
    (declare (type u8 do-swap))
    (cond ((not fcm)
           ;; 1-cycle auto mode: unconditional swap + schedule active-display erase
           (setq do-swap 1 *vdp1-erase-pending* 1))
          ((= *vdp1-fbcr-written* 1)
           ;; Manual mode: one-shot on FBCR write (FCT=1 swaps, FCT=0 schedules active-display erase only)
           (setq *vdp1-fbcr-written* 0)
           (if fct
               (setq do-swap 1)
               (setq *vdp1-erase-pending* 1))))
    (when (= do-swap 1)
      (if (= (logand *vdp1-ptmr* 3) 2)
          (progn
            (when (saturn-vdp-threaded-p)
              (setq *vdp-async-dirty* (logior *vdp-async-dirty* 3)))
            (saturn-vdp-push +vdp-op-swap-exec+ *vdp1-tvmr*)
            (scu-raise-irq +scu-irq-vdp1+))
          (progn
            (when (saturn-vdp-threaded-p)
              (setq *vdp-async-dirty* (logior *vdp-async-dirty* 2)))
            (saturn-vdp-push +vdp-op-swap+ 0)))))
  nil)

(defun vdp1-exec ()
  "Dispatch VDP1 command table execution into the Draw buffer onto SATURN-VDP and raise SCU VDP1 IRQ."
  (when (saturn-vdp-threaded-p)
    (setq *vdp-async-dirty* (logior *vdp-async-dirty* 1)))
  (saturn-vdp-push +vdp-op-exec+ *vdp1-tvmr*)
  (scu-raise-irq +scu-irq-vdp1+)
  nil)

;;; ---- VDP2 (05F80000h..05F801FFh) -----------------------------------------------------------

;; the picture is ISA.SATVDP:VDP2 (src/isa/satvdp/vdp2.lisp), and all lines are what the registers and the memories have as the
;; vertical blank begins. The program goes on then: what the lines read is kept
(define-layer-rows vdp2-picture vdp2
  (:now *screen-w* *screen-h*)
  (vram i (mem-read 16 (+ +vdp2-vram+ (* 2 i))) :page 512 :seen (p (vdp2-page-seen-p p)))
  (cram i (mem-read 16 (+ +vdp2-cram+ (* 2 i))) :page 256)
  (frame i (mem-read 16 (+ +vdp1-fb-disp+ (* 2 i))) :page 512 :seen (p (<= p *screen-h*))) ; a row a page, and dots 512 on are the next row's
  (r i (aref *vdp2-regs* i))
  (colours i (bgr555-to-rgb888 i) :still 0))

(defun vdp2-page-seen-p (p)
  "may the picture read the 512 words P of video memory? Always true when tilemaps, 24-bit bitmaps, scroll, large bitmaps or line windows are active."
  (declare (type u32 p))
  (let* ((bgon (aref *vdp2-regs* #x10))
         (chctla (aref *vdp2-regs* #x14))
         (nbg0-bm (and (logbitp 0 bgon) (logbitp 1 chctla)))
         (any-other (or (logbitp 1 bgon) (logbitp 2 bgon) (logbitp 3 bgon) (logbitp 4 bgon) (logbitp 5 bgon)
                        (and (logbitp 0 bgon) (not (logbitp 1 chctla)))
                        (and nbg0-bm (or (>= (ldb (byte 3 4) chctla) 4)
                                         (/= (logand chctla #x0C) 0)
                                         (/= (logand (aref *vdp2-regs* #x3A) #x7FF) 0)
                                         (/= (logand (aref *vdp2-regs* #x4D) #x0F) 0)))
                        (logbitp 15 (aref *vdp2-regs* #x54))
                        (logbitp 15 (aref *vdp2-regs* #x56))
                        (/= (logand (aref *vdp2-regs* #x74) #x3F) 0)
                        (logbitp 15 (aref *vdp2-regs* #x6C))
                        (logbitp 15 (aref *vdp2-regs* #x6E)))))
    (declare (type u16 bgon chctla))
    (if any-other
        t
        (let ((row (logand (- p (ash (logand (aref *vdp2-regs* #x1E) 7) 7)) 511)))
          (declare (type u32 row))
          (or (= p (ash (logior (ash (logand (aref *vdp2-regs* #x56) 3) 16) (aref *vdp2-regs* #x57)) -9))
              (<= row (if (logbitp 5 chctla) *screen-h* (ash (+ *screen-h* 1) -1))))))))

(defun vdp2-render-frame ()
  "the picture of the back colour, NBG0's bitmap and the VDP1's frame buffer"
  (saturn-vdp-sync-all)
  (vdp2-picture-all-lines *screen-h*)
  nil)
