;;;; mem.lisp - MicroBlaze IMM prefix, loads/stores, LL/SC, MSR/SPR, FSL and cache ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MBREF] chapter 5 (Instruction Set): 38 instructions covering the 16-bit
;;;; IMM prefix latch, byte/halfword/word loads and stores (normal, reversed
;;;; endian, extended address, immediate offset, and lwx/swx atomic LL/SC),
;;;; MSR/SPR access, memory barrier, FSL stream channels, and cache ops.

(in-package :isa.microblaze)

;;; ---- IMM prefix (latches upper 16 bits for the next Type B instruction) ---

(defmb imm (:asm "imm" imm) (:doc "Latch Upper 16-Bit Immediate for Next Instruction")
  (setf (mb-imm-val cpu) (wrap 32 (ash imm 16))
        (mb-imm-valid cpu) 1
        (mb-imm-set cpu) 1))

;;; ---- Loads (normal, reversed endian, extended address, LL, immediate) -----

(defmb lbu (:asm "lbu" rd ra rb) (:doc "Load Byte Unsigned")
  (set-reg gpr rd (mb-load 8 (wrap 32 (+ (reg gpr ra) (reg gpr rb))))))

(defmb lbur (:asm "lbur" rd ra rb) (:doc "Load Byte Unsigned Reversed")
  (set-reg gpr rd (mb-load-rev 8 (wrap 32 (+ (reg gpr ra) (reg gpr rb))))))

(defmb lbuea (:asm "lbuea" rd ra rb) (:doc "Load Byte Unsigned Extended Address")
  (declare (ignore ra))
  (set-reg gpr rd (mb-load 8 (reg gpr rb))))

(defmb lbui (:asm "lbui" rd ra (imm16 imm)) (:doc "Load Byte Unsigned Immediate")
  (set-reg gpr rd (mb-load 8 (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm))))))

(defmb lhu (:asm "lhu" rd ra rb) (:doc "Load Halfword Unsigned")
  (set-reg gpr rd (mb-load 16 (wrap 32 (+ (reg gpr ra) (reg gpr rb))))))

(defmb lhur (:asm "lhur" rd ra rb) (:doc "Load Halfword Unsigned Reversed")
  (set-reg gpr rd (mb-load-rev 16 (wrap 32 (+ (reg gpr ra) (reg gpr rb))))))

(defmb lhuea (:asm "lhuea" rd ra rb) (:doc "Load Halfword Unsigned Extended Address")
  (declare (ignore ra))
  (set-reg gpr rd (mb-load 16 (reg gpr rb))))

(defmb lhui (:asm "lhui" rd ra (imm16 imm)) (:doc "Load Halfword Unsigned Immediate")
  (set-reg gpr rd (mb-load 16 (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm))))))

(defmb lw (:asm "lw" rd ra rb) (:doc "Load Word")
  (set-reg gpr rd (mb-load 32 (wrap 32 (+ (reg gpr ra) (reg gpr rb))))))

(defmb lwr (:asm "lwr" rd ra rb) (:doc "Load Word Reversed")
  (set-reg gpr rd (mb-load-rev 32 (wrap 32 (+ (reg gpr ra) (reg gpr rb))))))

(defmb lwea (:asm "lwea" rd ra rb) (:doc "Load Word Extended Address")
  (declare (ignore ra))
  (set-reg gpr rd (mb-load 32 (reg gpr rb))))

(defmb lwx (:asm "lwx" rd ra rb) (:doc "Load Word Exclusive (sets LL reservation, clears MSR.C)")
  (let ((addr (logandc2 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) 3)))
    (set-reg gpr rd (mb-load 32 addr))
    (setf (mb-lr-valid cpu) 1
          (mb-lr-addr cpu) addr)
    (mb-set-carry 0)))

(defmb lwi (:asm "lwi" rd ra (imm16 imm)) (:doc "Load Word Immediate")
  (set-reg gpr rd (mb-load 32 (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm))))))

;;; ---- Stores (normal, reversed endian, extended address, SC, immediate) ----

(defmb sb (:asm "sb" rd ra rb) (:doc "Store Byte")
  (mb-store 8 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) (reg gpr rd)))

(defmb sbr (:asm "sbr" rd ra rb) (:doc "Store Byte Reversed")
  (mb-store-rev 8 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) (reg gpr rd)))

(defmb sbea (:asm "sbea" rd ra rb) (:doc "Store Byte Extended Address")
  (declare (ignore ra))
  (mb-store 8 (reg gpr rb) (reg gpr rd)))

(defmb sbi (:asm "sbi" rd ra (imm16 imm)) (:doc "Store Byte Immediate")
  (mb-store 8 (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm))) (reg gpr rd)))

(defmb sh (:asm "sh" rd ra rb) (:doc "Store Halfword")
  (mb-store 16 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) (reg gpr rd)))

(defmb shr (:asm "shr" rd ra rb) (:doc "Store Halfword Reversed")
  (mb-store-rev 16 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) (reg gpr rd)))

(defmb shea (:asm "shea" rd ra rb) (:doc "Store Halfword Extended Address")
  (declare (ignore ra))
  (mb-store 16 (reg gpr rb) (reg gpr rd)))

(defmb shi (:asm "shi" rd ra (imm16 imm)) (:doc "Store Halfword Immediate")
  (mb-store 16 (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm))) (reg gpr rd)))

(defmb sw (:asm "sw" rd ra rb) (:doc "Store Word")
  (mb-store 32 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) (reg gpr rd)))

(defmb swr (:asm "swr" rd ra rb) (:doc "Store Word Reversed")
  (mb-store-rev 32 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) (reg gpr rd)))

(defmb swea (:asm "swea" rd ra rb) (:doc "Store Word Extended Address")
  (declare (ignore ra))
  (mb-store 32 (reg gpr rb) (reg gpr rd)))

(defmb swx (:asm "swx" rd ra rb) (:doc "Store Word Exclusive (MSR.C = 0 on success, 1 on fail)")
  (let ((addr (logandc2 (wrap 32 (+ (reg gpr ra) (reg gpr rb))) 3)))
    (if (and (/= (mb-lr-valid cpu) 0) (= (mb-lr-addr cpu) addr))
        (progn
          (mb-store 32 addr (reg gpr rd))
          (mb-set-carry 0))
        (mb-set-carry 1))
    (setf (mb-lr-valid cpu) 0)))

(defmb swi (:asm "swi" rd ra (imm16 imm)) (:doc "Store Word Immediate")
  (mb-store 32 (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm))) (reg gpr rd)))

;;; ---- MSR, SPR, Memory Barrier, FSL Streams and Cache Ops ------------------

(defmb mfs (:asm "mfs" rd e rs) (:doc "Move From Special-Purpose Register")
  (declare (ignore e))
  (set-reg gpr rd (let ((idx rs))
                    (case idx
                      (#x0000 (mb-pc cpu))
                      (#x0001 (reg msr))
                      (#x0003 (reg ear))
                      (#x0005 (reg esr))
                      (#x0007 (reg fsr))
                      (#x000B (reg btr))
                      (#x000D (reg edr))
                      (t (aref (mb-spr cpu) (logand idx #x3F)))))))

(defmb mts (:asm "mts" e ra rs) (:doc "Move To Special-Purpose Register")
  (declare (ignore e))
  (let ((idx rs)
        (val (reg gpr ra)))
    (let ((v (wrap 32 val)))
      (case idx
        (#x0001
         (let ((cbit (bit-at v 2)))
           (set-reg msr (dpb cbit (byte 1 31) v))))
        (#x0003 (set-reg ear v))
        (#x0005 (set-reg esr v))
        (#x0007 (set-reg fsr (logand v #x1F)))
        (#x000B (set-reg btr v))
        (#x000D (set-reg edr v))
        (t (setf (aref (mb-spr cpu) (logand idx #x3F)) v))))))

(defmb msrclr (:asm "msrclr" rd imm) (:doc "Read Old MSR to rD and Clear Bit Mask")
  (let* ((old (reg msr))
         (next (logandc2 (logandc2 old imm) #x400)))
    (set-reg gpr rd old)
    (set-reg msr (dpb (bit-at next 2) (byte 1 31) next))))

(defmb msrset (:asm "msrset" rd imm) (:doc "Read Old MSR to rD and Set Bit Mask")
  (let* ((old (reg msr))
         (next (logandc2 (logior old imm) #x400)))
    (set-reg gpr rd old)
    (set-reg msr (dpb (bit-at next 2) (byte 1 31) next))))

(defmb mbar (:asm "mbar" imm) (:doc "Memory Barrier")
  (declare (ignore imm))
  nil)

(defmb get (:asm "get" rd ctrl imm) (:doc "Read FSL Stream Channel")
  (declare (ignore ctrl))
  (set-reg gpr rd (aref (mb-fsl cpu) (logand imm 15)))
  (mb-set-carry 0))

(defmb getd (:asm "getd" rd rb ctrl) (:doc "Read Dynamic FSL Stream Channel")
  (declare (ignore ctrl))
  (set-reg gpr rd (aref (mb-fsl cpu) (logand (reg gpr rb) 15)))
  (mb-set-carry 0))

(defmb put (:asm "put" ra ctrl imm) (:doc "Write FSL Stream Channel")
  (declare (ignore ctrl))
  (setf (aref (mb-fsl cpu) (logand imm 15)) (reg gpr ra))
  (mb-set-carry 0))

(defmb putd (:asm "putd" ra rb ctrl) (:doc "Write Dynamic FSL Stream Channel")
  (declare (ignore ctrl))
  (setf (aref (mb-fsl cpu) (logand (reg gpr rb) 15)) (reg gpr ra))
  (mb-set-carry 0))

(defmb wdc (:asm "wdc") (:doc "Write Data Cache (architectural no-op)")
  nil)

(defmb wic (:asm "wic") (:doc "Write Instruction Cache (architectural no-op)")
  nil)
