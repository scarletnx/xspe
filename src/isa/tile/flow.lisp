;;;; flow.lisp - Tilera TILE-Gx branches, jumps, calls, SPR and system instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

;;; ---- Conditional branches (17-bit signed bundle offset * 8 bytes) ---------

(defmacro def-gx-br (name pred)
  `(deftilegx ,name (:doc "TILE-Gx conditional branch")
     (let ((v (tile-r-read cpu ra)))
       (when ,pred
         (let ((off (ash (tile-sext64 (logior (ash broff1 6) broff0) 17) 3)))
           (setf (tile-npc cpu) (wrap 64 (+ (tile-pc cpu) off))))))))

(def-gx-br beqz  (= v 0))
(def-gx-br beqzt (= v 0))
(def-gx-br bnez  (/= v 0))
(def-gx-br bnezt (/= v 0))
(def-gx-br bltz  (< (tile-s64 v) 0))
(def-gx-br bltzt (< (tile-s64 v) 0))
(def-gx-br bgez  (>= (tile-s64 v) 0))
(def-gx-br bgezt (>= (tile-s64 v) 0))
(def-gx-br blez  (<= (tile-s64 v) 0))
(def-gx-br blezt (<= (tile-s64 v) 0))
(def-gx-br bgtz  (> (tile-s64 v) 0))
(def-gx-br bgtzt (> (tile-s64 v) 0))
(def-gx-br blbc  (= (logand v 1) 0))
(def-gx-br blbct (= (logand v 1) 0))
(def-gx-br blbs  (/= (logand v 1) 0))
(def-gx-br blbst (/= (logand v 1) 0))

;;; ---- Jumps, calls and LNK -------------------------------------------------

(deftilegx j (:doc "Unconditional PC-relative jump (27-bit bundle offset)")
  (let ((off (ash (tile-sext64 jumpoff 27) 3)))
    (setf (tile-npc cpu) (wrap 64 (+ (tile-pc cpu) off)))))

(deftilegx jal (:doc "Jump and link (sets lr = pc + 8)")
  (let ((off (ash (tile-sext64 jumpoff 27) 3)))
    (tile-r-write cpu +treg-lr+ (wrap 64 (+ (tile-pc cpu) 8)))
    (setf (tile-npc cpu) (wrap 64 (+ (tile-pc cpu) off)))))

(deftilegx jr    (:doc "Jump register")         (setf (tile-npc cpu) (tile-r-read cpu ra)))
(deftilegx jrp   (:doc "Jump register (pred)")  (setf (tile-npc cpu) (tile-r-read cpu ra)))
(deftilegx jalr  (:doc "Jump and link register")
  (tile-r-write cpu +treg-lr+ (wrap 64 (+ (tile-pc cpu) 8)))
  (setf (tile-npc cpu) (tile-r-read cpu ra)))
(deftilegx jalrp (:doc "Jump and link register (pred)")
  (tile-r-write cpu +treg-lr+ (wrap 64 (+ (tile-pc cpu) 8)))
  (setf (tile-npc cpu) (tile-r-read cpu ra)))

(deftilegx lnk (:doc "Write next bundle PC (pc + 8) to rd")
  (tile-r-write cpu rd (wrap 64 (+ (tile-pc cpu) 8))))

;;; ---- SPR access, interrupts, traps and NOPs -------------------------------

(deftilegx mfspr (:doc "Move from Special Purpose Register")
  (tile-r-write cpu rd (tile-spr-read cpu mfspr)))

(deftilegx mtspr (:doc "Move to Special Purpose Register")
  (let ((spr (logior (ash mtspr1 6) mtspr0)))
    (tile-spr-write cpu spr (tile-r-read cpu ra))))

(deftilegx iret (:doc "Return from interrupt/exception (PC = EX_CONTEXT_0_0)")
  (setf (tile-npc cpu) (tile-ex0 cpu)))

(deftilegx swint0 (:doc "Software interrupt 0") (setf (tile-exc-arg cpu) 0) (raise :swint))
(deftilegx swint1 (:doc "Software interrupt 1") (setf (tile-exc-arg cpu) 1) (raise :swint))
(deftilegx swint2 (:doc "Software interrupt 2") (setf (tile-exc-arg cpu) 2) (raise :swint))
(deftilegx swint3 (:doc "Software interrupt 3") (setf (tile-exc-arg cpu) 3) (raise :swint))

(deftilegx ill  (:doc "Illegal instruction / BPT / RAISE trap") (raise :illegal))
(deftilegx nap  (:doc "Low-power nap") (raise :nap))
(deftilegx nop  (:doc "No operation") nil)
(deftilegx fnop (:doc "Fetch/issue no operation") nil)
