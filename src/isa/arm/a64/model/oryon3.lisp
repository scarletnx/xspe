;;;; oryon3.lisp - the A64 model of Qualcomm Oryon PartNum 3 (SM8975 / Hawi, Snapdragon 8 Elite Extreme Gen 6).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Custom 64-bit Qualcomm Oryon PartNum 3 CPU complex on SM8975 ("hawi", Motorola Signature 27 "wukong",
;;;; Android 17 kernel release MMI-A172CW.36-19-4 [MOTMSM-SM8975], GPL-2.0-only, facts only):
;;;;
;;;;   Cluster topology (8 cores, 3 clusters, 2+3+3 layout, ARMv9-A AArch64-only):
;;;;     - Efficiency cluster (CPU 0-2): qcom,oryon-3-2, MIDR_EL1 #x512F0031, up to ~3.7 GHz *(unverified)*
;;;;     - Performance cluster (CPU 3-5): qcom,oryon-3-1, MIDR_EL1 #x511F0031, SVE/SVE2/SME, up to ~4.0 GHz *(unverified)*
;;;;     - Prime cluster (CPU 6-7):       qcom,oryon-3-0, MIDR_EL1 #x510F0031, PAC/BTI/RNG, up to ~5.0 GHz
;;;;
;;;;   Cache hierarchy:
;;;;     - 16 MiB shared Qualcomm Oryon Flex L2 cache across clusters; L1I/L1D per-core sizes and associativity
;;;;       (64 KiB 4-way estimated below) and exact CCSIDR_EL1/CLIDR_EL1/CTR_EL0 encodings are *(unverified)*.
;;;;
;;;;   System features (EL0..EL3 + stage-1 4 KiB MMU + ARMv9 ISA extensions):
;;;;     :el2 :el3 :mmu      full exception levels EL0..EL3, stage-1 MMU, physical bus (el.lisp, mmu.lisp, bus.lisp)
;;;;     :lor :rcpc :rcpc2   LDLAR/STLLR, LDAPR, LDAPUR/STLUR (ARMv8.1/8.3/8.4)
;;;;     :lse :lse2          atomics (CAS/LDADD/SWP) and unaligned atomic rules
;;;;     :rdm :dotprod :i8mm SQRDMLAH/SQRDMLSH, SDOT/UDOT, USDOT/SUDOT
;;;;     :fp16 :bf16 :frintts half-precision FP, BFloat16 BFCVT, FRINT32/64
;;;;     :jscvt :flagm :ras  FJCVTZS, CFINV/RMIF/SETF8/16, ESB
;;;;     :pauth :pauth2 :qarma5 pointer authentication (PAC/AUT/XPAC, QARMA5)
;;;;     :bti :dgh :mte      branch target identification, DC GVA/GZVA, memory tagging
;;;;     :sve :sve2          SVE/SVE2 at 128-bit vector length (:sve-vl 16; SME noted in metadata, not yet in isa.a64)
;;;;     :aes :pmull :sha1 :sha2 :crc32 cryptographic and CRC32 extensions
;;;;
;;;;   Exact ID_AA64* bitfields, SCTLR_ELx reset values, microarchitectural queue depths, and execution port
;;;;   latencies are *(unverified)* (estimated from wide-OoO Oryon / SM8750 Oryon Prime measurements in cost.lisp).

(in-package :isa.a64)

(defmodel oryon3 :family a64 :isa a64
  :doc "Qualcomm Oryon 3 (SM8975 / Hawi): ARMv9-A AArch64 EL0-EL3, MMU, 2+3+3 clusters, SVE2 (128-bit), PAuth2, BTI, MTE"
  ;; Microarchitectural estimates scaled from SM8750 Oryon Prime (cost.lisp) *(unverified)*.
  :aes-costs ((:key-first 2 0.33 1) (:mix 2 0.33 1))
  :crc-costs ((:clmul 2 0.33 1) (:crc32 2 0.33 1))
  :ctr-layout (:vector-budget 20 :gpr-budget 8 :branch-bytes 4 :pad-step 4 :lane-overhead 8)
  :cache-line 64 :l1i-size 65536 :l1i-ways 4 :l1d-size 65536 :l1d-ways 4
  :l2-size 16777216 :l2-ways 16
  :load-use-latency 3 :mispredict 14 :taken-branch-penalty 1
  :rob-entries 512 :int-prf 384 :vec-prf 384 :load-queue 160 :store-queue 128
  :bypass-domain-penalty 2 :store-forward-ok-lat 3 :store-forward-fail-lat 12
  :wide-pipe-mode :none :wide-freq-penalty 0.0
  :prefetch-streams 32 :prefetch-peak-lines 32 :prefetch-max-stride 4096
  :prefetch-patterns (:unit-stream :const-stride :spatial-region :indirect-table) :prefetch-page-stop-p t
  :dram-channels 4 :dram-subchannels 2 :dram-bank-groups 8 :dram-channel-stride 256 :dram-row-bytes 4096
  :dram-trefi-ns 3900 :dram-trfc-ns 260 :dram-trcd-rp-ns 26 :dram-tccd-s-cyc 4 :dram-tccd-l-cyc 8
  :dram-base-lat-cyc 260 :cpu-ghz-tenths 50 :tlb-l1-entries 128 :tlb-l2-entries 2048 :tlb-miss-walk-cyc 24
  ;; Ultra-wide OoO Oryon 3 Prime ports *(unverified)*: 6 ALU, 2 MAC, 3 load, 2 store, 2 branch, 4 NEON/SVE.
  :ports ("B" "I" "M" "L" "S" "V0" "V1" "V2" "V3")
  :port-caps (("B" . 2) ("I" . 6) ("M" . 2) ("L" . 3) ("S" . 2)
              ("V0" . 1) ("V1" . 1) ("V2" . 1) ("V3" . 1))
  :pipe-width 8 :pipe-queue 32 :macro-fusion t :vector-regs 32 :gpr-regs 31
  :port-classes ((:alu 1 0.17 1 ("I"))
                 (:cmp 1 0.17 1 ("I") :fusible :branch)
                 (:load 3 0.33 1 ("L"))
                 (:store 1 0.5 1 ("S"))
                 (:vec-alu 2 0.25 1 ("V0" "V1" "V2" "V3"))
                 (:vec-shuffle 2 0.5 1 ("V0" "V1"))
                 (:crypto-round 2 0.5 1 ("V0" "V1"))
                 (:branch 1 0.5 1 ("B"))
                 (:serialize 20 20 8 ("I" "M") :serializing t))
  :features (:el2 :el3 :mmu :lor :rcpc :rcpc2 :lse :lse2 :rdm :jscvt :dotprod :fp16 :flagm :frintts
             :ras :pauth :pauth2 :qarma5 :bti :dgh :bf16 :sve :sve2 :i8mm :mte
             :aes :pmull :sha1 :sha2 :crc32)
  ;; Primary MIDR_EL1: Prime cluster qcom,oryon-3-0 (#x510F0031).
  ;; Full 3-cluster topology: (cluster-kind cores midr max-mhz)
  :midr #x510F0031
  :cluster-midrs (#x512F0031 #x511F0031 #x510F0031)
  :clusters ((:eff 3 #x512F0031 3700) (:perf 3 #x511F0031 4000) (:prime 2 #x510F0031 5000))
  :revidr 0
  :ctr #x8444C004
  :dczid 4
  :clidr #x0A200023
  :ccsidr (#x703FE01A #x203FE01A #x71FFE07A)
  ;; ID_AA64PFR0 PFR1 DFR0 DFR1 AFR0 AFR1 ISAR0 ISAR1 MMFR0 MMFR1 *(unverified)*
  ;; PFR0: EL0-EL3 AArch64-only (1), FP16 (1), AdvSIMD FP16 (1), GICv3 sysreg (1), RAS (1), SVE (1), DIT (1)
  ;; PFR1: BT (1), SSBS (2), MTE (2)
  ;; ISAR0: AES+PMULL (2), SHA1 (1), SHA2+512 (2), CRC32 (1), Atomic (2), RDM (1), TS/FlagM (2), DP (1), RNDR (1)
  ;; ISAR1: DPB (2), APA/PAuth2 (3), JSCVT (1), FCMA (1), LRCPC2 (2), FRINTTS (1), GPA (1), DGH (1), BF16 (1), I8MM (1)
  ;; MMFR0: PARange 48-bit (5), ASIDBits 16-bit (2), TGran4/16/64 supported
  :id-aa64 (#x0001001111111111 #x0000000000000221 #x0000000010305408 0 0 0
            #x0001100021112122 #x0011011101211302 #x0000000000001125 #x0000000000000001)
  ;; AArch32 not implemented on Oryon 3
  :id-a32 (0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)
  :pa-bits 48
  :va-bits 48
  ;; SCTLR_EL1, SCTLR_EL2, SCTLR_EL3 at reset *(unverified)*
  :sctlr (#x30D00800 #x30C50838 #x30C50838)
  :sve-vl 16
  :mte-access t
  :gcr-exclude 0
  :gcr-rrnd t)
