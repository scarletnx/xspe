;;;; mipssim.lisp - MIPSsim simulator board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; QEMU MIPSsim simulator platform *(unverified)* [QEMU]: ISA I/O window at
;;;; 0x1FD00000 with NS16550A serial at +0x3F8 and 4 MiB BIOS ROM at 0x1FC00000.

(in-package :sys.malta)

(defmodel mipssim :family mipsbrd :role :machine
  :doc "MIPSsim simulator board: ISA I/O NS16550A UART + BIOS ROM"
  :features (:mipssim :isa-io :pflash)
  :dram-mib 128
  :cpu-hz 100000000
  :isa-io-base #x1FD00000
  :uart-mmio-base 0
  :uart-stride 1
  :north-base 0
  :fpga-base 0
  :flash-base #x1FC00000
  :flash-size #x00400000
  :reset-pc #xBFC00000)
