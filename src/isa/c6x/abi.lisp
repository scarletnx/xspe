;;;; abi.lisp - Texas Instruments TMS320C6000 (C6x) calling conventions (EABI and COFF).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [TIC6X-CPU]: dual 32-bit register files A0..A31 (side A) and B0..B31 (side B). DWARF numbers [TIC6X-EABI, Table
;; 12-1]: 0-15 A0-A15, 16-31 B0-B15, 32 reserved, 33-36 PCE1 IRP IFR NRP, 37-52 A16-A31, 53-68 B16-B31; GCC's
;; debugger_register_map agrees.
(defabi-isa c6x
  :gprs ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
         "A16" "A17" "A18" "A19" "A20" "A21" "A22" "A23" "A24" "A25" "A26" "A27" "A28" "A29" "A30" "A31"
         "B0" "B1" "B2" "B3" "B4" "B5" "B6" "B7" "B8" "B9" "B10" "B11" "B12" "B13" "B14" "B15"
         "B16" "B17" "B18" "B19" "B20" "B21" "B22" "B23" "B24" "B25" "B26" "B27" "B28" "B29" "B30" "B31")
  :dwarf ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
          "B0" "B1" "B2" "B3" "B4" "B5" "B6" "B7" "B8" "B9" "B10" "B11" "B12" "B13" "B14" "B15"
          nil nil nil nil nil
          "A16" "A17" "A18" "A19" "A20" "A21" "A22" "A23" "A24" "A25" "A26" "A27" "A28" "A29" "A30" "A31"
          "B16" "B17" "B18" "B19" "B20" "B21" "B22" "B23" "B24" "B25" "B26" "B27" "B28" "B29" "B30" "B31"))

;; TI C6000 ELF EABI [TIC6X-EABI, 2.1, 3.2 to 3.5, 4.4.1] [TIC6X-GCC]: the first ten arguments have A4, B4, A6, B6,
;; A8, B8, A10, B10, A12, B12. One of 33 to 64 bits takes one of them with the odd register above it (A5:A4, B5:B4);
;; :args and :u64-arg-align cannot say that: they pair two neighbours of the list, so no 64-bit argument may be
;; placed by them. The others are on the stack from SP + 4, an 8-byte one at SP + 8; so is the last named argument
;; of a variadic function, and all after it. The result is in A4 or A5:A4. A3 has the address for a struct of more
;; than 8 bytes, B3 the return address, B14 is DP, B15 SP (always a multiple of 8). A10-A15 and B10-B15 are kept, and
;; the control registers ILC and RILC. The ABI names no frame pointer; the compilers use A15. long is 32 bits,
;; char signed, long double a double, wchar_t unsigned int, a 64-bit type has alignment 8.
(defabi c6x-eabi :isa c6x :ref "[TIC6X-EABI] [TIC6X-GCC]"
  :unwind :flag
  :frame (:linkage 4 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "B15" :grows :down :align 8 :red-zone 0
  :fp "A15" :fp-optional t :link "B3"
  :args (:int ("A4" "B4" "A6" "B6" "A8" "B8" "A10" "B10" "A12" "B12"))
  :results (:int ("A4" "A5"))
  :struct-result "A3"
  :callee-saved ("A10" "A11" "A12" "A13" "A14" "A15" "B10" "B11" "B12" "B13" "B14" "B15")
  :reserved ((:gp "B14"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; TI C6000 legacy COFF ABI: long is a 40-bit integer in 8 bytes of memory, aligned to 8 [TIC6X-EABI, 2.1 and
;; 2.3]. That its registers are those of the EABI is *(unverified: from memory)*. The C model has no 40-bit
;; arithmetic: :long 8 gives the size and alignment, not the range.
(defabi c6x-coff :isa c6x :ref "[TIC6X-EABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 4 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "B15" :grows :down :align 8 :red-zone 0
  :fp "A15" :fp-optional t :link "B3"
  :args (:int ("A4" "B4" "A6" "B6" "A8" "B8" "A10" "B10" "A12" "B12"))
  :results (:int ("A4" "A5"))
  :struct-result "A3"
  :callee-saved ("A10" "A11" "A12" "A13" "A14" "A15" "B10" "B11" "B12" "B13" "B14" "B15")
  :reserved ((:gp "B14"))
  :c-model (:char-signed t :long 8 :ldouble 8 :max-align 8)
  :object-model nil)
