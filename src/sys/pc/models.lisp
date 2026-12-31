;;;; models.lisp - every PC this machine can be: one row each (table.lisp has the row's form).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The boards' rows are facts of 86Box's machine table and board files ([86BOX]: src/machine/machine_table.c and
;;;; m_*.c, commit 3434f88, GPL-2.0-or-later, by Sarah Walker, Miran Grca, Fred N. van Kempen, Jasmine Iwanek,
;;;; Tiseno100, RichardG, EngiNerd and the 86Box project's other authors), written here as data. They name the files
;;;; of 86Box's ROM set (a path below its machines/ directory, "../" for its root); no file of it is in this tree.

(in-package :sys.pc)

;;; ---- emulators' PCs: no board of history, their devices as QEMU has them ([QEMU-PC] *(unverified)*) ----

;; Intel 82441FX PMC ([440FX]) + 82371SB PIIX3 ([PIIX3]) + 82371AB PIIX4 PM ([PIIX4]); 3 GiB PCI hole
(defpc "i440fx" "PC (Intel 440FX PMC + PIIX3 ISA/IDE + PIIX4 ACPI PM + APIC)"
  :type :emulated :cpu (:any)
  :chipset :intel-440fx :bus (:isa :isa16 :pci)
  :ram (16384 132120576 1024) :ram-default 131072
  :features (:qemu :pci :i440fx :piix3 :apic :acpi :fwcfg :vga :pflash)
  :pci-hole #xC0000000 :vga-devfn 16 :ide-devfn 9 :pm-devfn 11)

;; IBM PC/AT's ISA bus with no PCI host bridge, I/O APIC or ACPI PM ([IBMAT])
(defpc "isapc" "IBM PC/AT (ISA-only: dual 8259A PIC, 8254 PIT, MC146818 RTC, IDE, legacy VGA)"
  :type :emulated :cpu (:any)
  :chipset :discrete :bus (:isa :isa16)
  :ram (16384 3670016 1024) :ram-default 65536
  :features (:qemu :isa-only :fwcfg :vga :pflash)
  :pci-hole #xE0000000)

;; i440fx with the Xen Platform PCI device (00:03.0, 5853:0001)
(defpc "xenfv" "PC XenFV (i440FX + PIIX3 + APIC + ACPI + Xen Platform PCI 5853:0001)"
  :type :emulated :cpu (:any)
  :chipset :intel-440fx :bus (:isa :isa16 :pci)
  :ram (16384 132120576 1024) :ram-default 131072
  :features (:qemu :pci :i440fx :piix3 :apic :acpi :fwcfg :vga :pflash :xen-platform)
  :pci-hole #xC0000000 :vga-devfn 16 :ide-devfn 9 :pm-devfn 11)

;;; ---- boards ----

(defpc "ibmpc" "[8088] IBM PC (1981)"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:cassette :isa)
  :ram (16 64 16) :nvram 0
  :kbc (:kbc-pc)
  :devices (:fdc-xt)
  :bios (("ibm5150_5700671" "IBM BIOS - Revision 5700671 (10/19/81)" (:linear #xFE000 #xA000 "ibmpc/BIOS_IBM5150_19OCT81_5700671_U33.BIN") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("ibm5150_5700051" "IBM BIOS - Revision 5700051 (04/24/81)" (:linear #xFE000 #xA000 "ibmpc/BIOS_IBM5150_24APR81_5700051_U33.BIN") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("glabios_040_8088" "GLaBIOS - Revision 0.4.0 (8088)" (:linear #xFE000 #xA000 "glabios/GLABIOS_0.4.0_8P.ROM") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("glabios_040_v20" "GLaBIOS - Revision 0.4.0 (V20)" (:linear #xFE000 #xA000 "glabios/GLABIOS_0.4.0_VP.ROM") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("diag_supersoft" "Supersoft Diagnostics" (:linear #xFE000 #xA000 "diagnostic/Supersoft_PCXT_8KB.bin") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("diag_ruuds" "Ruud's Diagnostic Rom" (:linear #xFE000 #xA000 "diagnostic/ruuds_diagnostic_rom_v5.4_8kb.bin") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("diag_xtramtest" "XT RAM Test" (:linear #xFE000 #xA000 "diagnostic/xtramtest_8k.bin") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))
         ("diag_windsorpost" "WindsorPOST" (:linear #xFE000 #xA000 "diagnostic/windsorpost_8k.bin") (:aux-linear #xF6000 #x8000 "ibmpc/ibm-basic-1.00.rom"))))

(defpc "ibmpc82" "[8088] IBM PC (1982)"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:cassette :isa)
  :ram (64 256 64) :nvram 0
  :kbc (:kbc-pc82)
  :devices (:fdc-xt)
  :bios (("ibm5150_1501476" "IBM BIOS - Revision 1501476 (10/27/82)" (:linear #xFE000 #xA000 "ibmpc82/BIOS_5150_27OCT82_1501476_U33.BIN") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("ibm5150_5000024" "IBM BIOS - Revision 5000024 (08/16/82)" (:linear #xFE000 #xA000 "ibmpc82/BIOS_5150_16AUG82_5000024_U33.BIN") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("glabios_040_8088" "GLaBIOS - Revision 0.4.0 (8088)" (:linear #xFE000 #xA000 "glabios/GLABIOS_0.4.0_8P.ROM") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("glabios_040_v20" "GLaBIOS - Revision 0.4.0 (V20)" (:linear #xFE000 #xA000 "glabios/GLABIOS_0.4.0_VP.ROM") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("diag_supersoft" "Supersoft Diagnostics" (:linear #xFE000 #xA000 "diagnostic/Supersoft_PCXT_8KB.bin") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("diag_ruuds" "Ruud's Diagnostic Rom" (:linear #xFE000 #xA000 "diagnostic/ruuds_diagnostic_rom_v5.4_8kb.bin") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("diag_xtramtest" "XT RAM Test" (:linear #xFE000 #xA000 "diagnostic/xtramtest_8k.bin") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))
         ("diag_windsorpost" "WindsorPOST" (:linear #xFE000 #xA000 "diagnostic/windsorpost_8k.bin") (:aux-linear #xF6000 #x8000 "ibmpc82/ibm-basic-1.10.rom"))))

(defpc "ibmpcjr" "[8088] IBM PCjr"
  :type :8088 :cpu (:8088)
  :clock (4772728 4772728)
  :chipset :discrete :bus (:cassette :sidecar)
  :ram (64 640 64) :nvram 0
  :flags (:video :video-only :keyboard :fdc :cartridge)
  :video :pcjr
  :devices (:i8255 :sn76489 :fdc-pcjr :ns8250)
  :bios ((nil nil (:linear #xF0000 #x10000 "ibmpcjr/bios.rom"))))

(defpc "ibmpcjx" "[8088] IBM PC JX"
  :type :8088 :cpu (:8088)
  :clock (4772728 4772728)
  :chipset :discrete :bus (:cassette)
  :ram (128 512 128) :nvram 0
  :flags (:video :video-only :keyboard :fdc :lpt-pri :gameport :cartridge)
  :devices (:pcjx-video :fdc-pcjx :lpt-port :i8255 :pcjx)
  :bios ((nil nil (:linear #xE8000 #x8000 "ibmpcjx/64X9708_E800_BASIC_JX100.BIN") (:linear #xF0000 #x6000 "ibmpcjx/5601JDA_F000_LOW_ROM.BIN") (:linear #xF6000 #x8000 "ibmpcjx/5601JDA_F600_BASIC_C120.BIN") (:linear #xFE000 #x2000 "ibmpcjx/5601JDA_FE00_ROM_BIOS.BIN"))))

(defpc "ibm5140" "[8088] IBM PC Convertible"
  :type :8088 :cpu (:80c88)
  :clock (4772728 4772728)
  :chipset :proprietary :bus ()
  :ram (256 640 128) :nvram 0
  :flags (:video :video-only :keyboard :fdc :lpt-pri :uart-pri)
  :devices (:fdc-ibm5140 :ibm5140-power :ibm5140)
  :bios ((nil nil (:linear #xF0000 #x10000 "ibm5140/BIOS.BIN"))))

(defpc "ibmxt" "[8088] IBM XT (1982)"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 256 64) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt)
  :bios (("ibm5160_1501512_5000027" "IBM BIOS - Revision 1501512 (11/08/82)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN") (:aux-linear #xF8000 #x6000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN"))
         ("ibm5160_1501512_6359116" "IBM BIOS - Revision 1501512 (11/08/82) (Alternate)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN") (:aux-linear #xF8000 #x6000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_6359116.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_6359116.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_6359116.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_6359116.BIN"))
         ("ibm5160_5000026_5000027" "IBM BIOS - Revision 5000026 (08/16/82)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt/BIOS_5160_16AUG82_U18_5000026.BIN") (:aux-linear #xF8000 #x6000 "ibmxt/BIOS_5160_16AUG82_U18_5000026.BIN") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_16AUG82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_16AUG82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_16AUG82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_16AUG82_U19_5000027.BIN"))
         ("glabios_040_8088" "GLaBIOS - Revision 0.4.0 (8088)" (:linear #xFE000 #x10000 "glabios/GLABIOS_0.4.0_8X.ROM") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN"))
         ("glabios_040_v20" "GLaBIOS - Revision 0.4.0 (V20)" (:linear #xFE000 #x10000 "glabios/GLABIOS_0.4.0_VX.ROM") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN"))
         ("diag_supersoft" "Supersoft Diagnostics" (:linear #xFE000 #x10000 "diagnostic/Supersoft_PCXT_32KB.bin") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN"))
         ("diag_ruuds" "Ruud's Diagnostic Rom" (:linear #xFE000 #x10000 "diagnostic/ruuds_diagnostic_rom_v5.4_32kb.bin") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN"))
         ("diag_xtramtest" "XT RAM Test" (:linear #xFE000 #x10000 "diagnostic/xtramtest_32k.bin") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN"))
         ("diag_windsorpost" "WindsorPOST" (:linear #xFE000 #x10000 :at #x6000 "diagnostic/windsorpost_8k.bin") (:aux-linear #xF8000 #x6000 "diagnostic/windsorpost_8k.bin"))))

(defpc "ibmxt86" "[8088] IBM XT (1986)"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (256 640 64) :nvram 0
  :kbc (:kbc-xt86)
  :devices (:fdc-xt)
  :bios (("ibm5160_050986" "IBM BIOS - Revision 1501512 (05/09/86)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt86/BIOS_5160_09MAY86_U18_59X7268_62X0890_27256_F800.BIN") (:aux-linear #xF8000 #x6000 "ibmxt86/BIOS_5160_09MAY86_U18_59X7268_62X0890_27256_F800.BIN") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))
         ("ibm5160_011086" "IBM BIOS - Revision 5000026 (01/10/86)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0851_27256_F800.BIN") (:aux-linear #xF8000 #x6000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0851_27256_F800.BIN") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_10JAN86_U19_62X0854_27256_F000.BIN"))
         ("ibm5160_011086_alt" "IBM BIOS - Revision 1501512 (01/10/86) (Alternate)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0852_27256_F800.BIN") (:aux-linear #xF8000 #x6000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0852_27256_F800.BIN") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_10JAN86_U19_62X0853_27256_F000.BIN"))
         ("glabios_040_8088" "GLaBIOS - Revision 0.4.0 (8088)" (:linear #xFE000 #x10000 "glabios/GLABIOS_0.4.0_8X.ROM") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))
         ("glabios_040_v20" "GLaBIOS - Revision 0.4.0 (V20)" (:linear #xFE000 #x10000 "glabios/GLABIOS_0.4.0_VX.ROM") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))
         ("diag_supersoft" "Supersoft Diagnostics" (:linear #xFE000 #x10000 "diagnostic/Supersoft_PCXT_32KB.bin") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))
         ("diag_ruuds" "Ruud's Diagnostic Rom" (:linear #xFE000 #x10000 "diagnostic/ruuds_diagnostic_rom_v5.4_32kb.bin") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))
         ("diag_xtramtest" "XT RAM Test" (:linear #xFE000 #x10000 "diagnostic/xtramtest_32k.bin") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))
         ("diag_windsorpost" "WindsorPOST" (:linear #xFE000 #x10000 :at #x6000 "diagnostic/windsorpost_8k.bin") (:aux-linear #xF8000 #x6000 "diagnostic/windsorpost_8k.bin") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN"))))

(defpc "ibm3270pc" "[8088] IBM 3270 PC"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :flags (:video :video-only)
  :kbc (:kbc-xt)
  :video :ibm3270pc-vid
  :devices (:fdc-xt :kbc-3270pc)
  :bios ((nil nil (:linear #xF8000 #x10000 "ibm3270pc/1501512.bin") (:aux-linear #xF6000 #x2000 "ibm3270pc/6359116.bin")))
  :aliases ("IBM 5271"))

(defpc "americxt" "[8088] American XT Computer"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "americxt/AMERICXT.ROM"))))

(defpc "amixt" "[8088] AMI XT clone"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "amixt/ami_8088_bios_31jan89.bin"))))

(defpc "ataripc3" "[8088] Atari PC 3"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xF8000 #x8000 "ataripc3/AWARD_ATARI_PC_BIOS_3.08.BIN") (:linear #xF8000 #x8000 "ataripc3/c101701-004 308.u61"))))

(defpc "bw230" "[8088] Bondwell BW230"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "bw230/bondwell.bin"))))

(defpc "mpc1600" "[8088] CDP MPC-1600"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 512 64) :nvram 0
  :kbc (:kbc-pc82)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "mpc1600/mpc4.34_merged.bin")))
  :aliases ("Columbia Data Products MPC-1600"))

(defpc "portable" "[8088] Compaq Portable"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 128) :nvram 0
  :flags (:keyboard)
  :kbc (:kbc-xt-compaq)
  :devices (:fdc-xt :lpt-port)
  :bios ((nil nil (:linear #xFE000 #x2000 "portable/compaq portable plus 100666-001 rev c u47.bin")))
  :aliases ("Compaq Portable Plus"))

(defpc "dtk" "[8088] DTK PIM-TB10-Z"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios (("dtk" "DTK ERSO BIOS - Revision 2.42" (:linear #xFE000 #x2000 "dtk/dtk_erso_2.42_2764.bin"))
         ("dtk_239" "DTK ERSO BIOS - Revision 2.39" (:linear #xFE000 #x2000 "dtk/PIM-TB10-Z.BIN"))))

(defpc "pcspirit" "[8088] Eagle PC Spirit"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :kbc (:kbc-pc82)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x4000 "pcspirit/u1101.bin") (:aux-linear #xFC000 #x2000 "pcspirit/u1103.bin"))))

(defpc "ergodatawxt" "[8088] ERGODATA Wild XT"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "ergodatawxt/ERGODATA Wild XT.bin"))))

(defpc "genxt" "[8088] Generic XT clone"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "genxt/pcxt.rom"))))

(defpc "glabios" "[8088] GLaBIOS"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "glabios/GLABIOS_0.4.0_8X.ROM"))))

(defpc "top88" "[8088] Hyosung Topstar 88T"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "top88/Hyosung Topstar 88T - BIOS version 3.0.bin"))))

(defpc "super16t" "[8088] Hyundai SUPER-16T"
  :type :8088 :cpu (:8088)
  :clock (4772728 8000000)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:kbc-xt-hyundai :fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "super16t/Hyundai SUPER-16T - System BIOS HEA v1.12Ta (16k)(MBM27128)(1986).BIN"))))

(defpc "super16te" "[8088] Hyundai SUPER-16TE"
  :type :8088 :cpu (:8088)
  :clock (0 10000000)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:kbc-xt-hyundai :fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "super16te/Hyundai SUPER-16TE - System BIOS v2.00Id (16k)(D27128A)(1989).BIN"))))

(defpc "jukopc" "[8088] Juko ST"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (512 1024 128) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:kbc-xt-jukost :fdc-xt :jukopc)
  :bios (("jukost" "Bios 2.30" (:linear #xFE000 #x2000 "jukopc/000o001.bin"))
         ("glabios_040_8088" "GLaBIOS 0.4.0 (8088)" (:linear #xFE000 #x2000 "glabios/GLABIOS_0.4.0_8S.ROM"))
         ("glabios_040_v20" "GLaBIOS 0.4.0 (V20)" (:linear #xFE000 #x2000 "glabios/GLABIOS_0.4.0_VS.ROM"))))

(defpc "kaypropc" "[8088] Kaypro PC"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "kaypropc/Kaypro_v2.03K.bin"))))

(defpc "pc500" "[8088] Multitech PC-500"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :kbc (:kbc-pc82)
  :devices (:fdc-xt :rtc58167)
  :bios (("pc500_330" "Multitech/Acer BIOS - Revision 3.30" (:linear #xFE000 #x2000 "pc500/rom330.bin"))
         ("pc500_310" "Multitech/Acer BIOS - Revision 3.1" (:linear #xFE000 #x2000 "pc500/rom310.bin")))
  :aliases ("Franklin PC 8000"))

(defpc "pc500plus" "[8088] Multitech PC-500+"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt :rtc58167)
  :bios (("pc500plus_406" "Multitech/Acer BIOS - Revision 4.06" (:linear #xFC000 #x4000 "pc500/rom406.bin"))
         ("pc500plus_403" "Multitech/Acer BIOS - Revision 4.03" (:linear #xFC000 #x4000 "pc500/rom403.bin"))
         ("pc500plus" "Multitech/Acer BIOS - Revision 4.04" (:linear #xFC000 #x4000 "pc500/rom404.bin"))))

(defpc "pc700" "[8088] Multitech PC-700"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :kbc (:kbc-pc82)
  :devices (:fdc-xt)
  :bios (("pc700" "Multitech/Acer BIOS - Revision 3.30" (:linear #xFE000 #x2000 "pc700/multitech pc-700 3.30.bin"))
         ("pc700_31" "Multitech/Acer BIOS - Revision 3.1" (:linear #xFE000 #x2000 "pc700/multitech pc-700 3.1.bin")))
  :aliases ("Siemens SICOMP PC 16 05"))

(defpc "pc4i" "[8088] NCR PC4i"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (256 640 128) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "pc4i/NCR_PC4i_BIOSROM_1985.BIN"))))

(defpc "cp1000" "[8088] Novotec CP-1000"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "cp1000/NOVOTEC_V-2_0.U35"))))

(defpc "m19" "[8088] Olivetti M19"
  :type :8088 :cpu (:8088)
  :clock (4772728 7159092)
  :chipset :proprietary :bus (:isa)
  :ram (256 640 128) :nvram 0
  :flags (:video :video-only :keyboard)
  :kbc (:kbc-xt-olivetti)
  :video :m19-vid
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "m19/Olivetti M19 Resident Diagnostics Rev 3.71.BIN"))))

(defpc "openxt" "[8088] OpenXT"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "openxt/pcxt31.bin"))))

(defpc "p3105" "[8088] Philips P3105/NMS9100"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (256 768 256) :nvram 0
  :flags (:xta)
  :kbc (:kbc-pc)
  :devices (:philips :xta-hd20 :fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "p3105/philipsnms9100.bin"))))

(defpc "pxxt" "[8088] Phoenix XT clone"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:kbc-xt :fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "pxxt/000p001.bin"))))

(defpc "pravetz16" "[8088] Pravetz 16"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-pravetz)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x10000 "pravetz16/BIOS_IMKO4_FE00.bin") (:aux-linear #xF4000 #x2000 "pravetz16/BIOS_IMKO4_F400.BIN") (:aux-linear #xF6000 #x2000 "pravetz16/BIOS_IMKO4_F600.BIN") (:aux-linear #xFA000 #x2000 "pravetz16/BIOS_IMKO4_FA00.BIN") (:aux-linear #xF8000 #x2000 "pravetz16/BIOS_IMKO4_F800.BIN") (:aux-linear #xFC000 #x2000 "pravetz16/BIOS_IMKO4_FC00.BIN")))
  :aliases ("IMKO-4"))

(defpc "mxl7t" "[8088] Pravetz-16ES"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "mxl7t/XL7_TURBO.BIN")))
  :aliases ("Micoms XL-7 Turbo"))

(defpc "pravetz16s" "[8088] Pravetz 16S"
  :type :8088 :cpu (:8088)
  :clock (4772728 12000000)
  :chipset :discrete :bus (:isa)
  :ram (512 1024 128) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "pravetz16s/PR16S.BIN")))
  :aliases ("CPU12 Plus"))

(defpc "pb8810" "[8088] Samsung SPC-3000V"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (256 640 128) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "pb8810/pb8088-8810-633acc631aba0345517682.bin")))
  :aliases ("Packard Bell PB500" "Packard Bell PB8810"))

(defpc "sansx16" "[8088] Sanyo SX-16"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (256 640 128) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x4000 "sansx16/tmm27128ad.bin.bin"))))

(defpc "europc" "[8088] Schneider EuroPC"
  :type :8088 :cpu (:8088-europc)
  :chipset :proprietary :bus (:isa)
  :ram (512 640 128) :nvram 16
  :flags (:keyboard :mouse :xta)
  :kbc (:kbc-xt)
  :devices (:europc)
  :bios ((nil nil (:linear #xF8000 #x8000 "europc/50145"))))

(defpc "pcxt" "[8088] Super PC"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xF8000 #x10000 "pcxt/u18.rom") (:aux-linear #xF0000 #x8000 "pcxt/u19.rom")))
  :aliases ("Turbo XT"))

(defpc "tandy1000sx" "[8088] Tandy 1000 SX"
  :type :8088 :cpu (:8088)
  :chipset :proprietary :bus (:isa)
  :ram (384 640 128) :nvram 0
  :flags (:video :video-only :keyboard)
  :kbc (:kbc-tandy)
  :video :tandy-1000-video
  :devices (:fdc-xt-tandy)
  :bios ((nil nil (:linearr #xF0000 #x20000 "tandy/tandy1t1.020"))))

(defpc "tandy1000hx" "[8088] Tandy 1000 HX"
  :type :8088 :cpu (:8088)
  :chipset :proprietary :bus (:isa)
  :ram (256 640 128) :nvram 0
  :flags (:video :video-only :keyboard)
  :kbc (:kbc-tandy)
  :video :tandy-1000hx-video
  :devices (:fdc-xt-tandy)
  :bios ((nil nil (:linear #xE0000 #x20000 "tandy1000hx/v020000.u12"))))

(defpc "to16" "[8088] Thomson TO16"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 768 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt :rtc58167)
  :bios ((nil nil (:linear #xF8000 #x8000 "to16/TO16_103.bin"))))

(defpc "t1000" "[8088] Toshiba T1000"
  :type :8088 :cpu (:8088)
  :chipset :proprietary :bus (:isa)
  :ram (512 1280 768) :nvram 64
  :flags (:video :keyboard)
  :kbc (:kbc-xt-t1x00)
  :video :t1000-video
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xF8000 #x8000 "t1000/t1000.rom"))))

(defpc "vendex" "[8088] Vendex HeadStart Turbo 888-XT"
  :type :8088 :cpu (:8088)
  :chipset :proprietary :bus (:isa)
  :ram (256 768 256) :nvram 0
  :flags (:fdc)
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt :vendex-xt-rtc-onboard)
  :bios (("vendex" "Phoenix ROM BIOS - Revision 2.03C" (:linear #xFC000 #x4000 "vendex/Vendex Turbo 888 XT - ROM BIOS - VER 2.03C.bin"))
         ("glabios_040_8088" "GLaBIOS - Revision 0.4.0 (8088)" (:linear #xFC000 #x4000 "glabios/GLABIOS_0.4.0_8TV.ROM"))
         ("glabios_040_v20" "GLaBIOS - Revision 0.4.0 (V20)" (:linear #xFC000 #x4000 "glabios/GLABIOS_0.4.0_VTV.ROM"))))

(defpc "ltxt" "[8088] VTech Laser Turbo XT"
  :type :8088 :cpu (:8088-vtech)
  :chipset :discrete :bus (:isa)
  :ram (256 640 64) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt :laserxt :kbc-xt-lxt3)
  :bios (("ltxt_v108" "Version 1.08" (:linear #xFE000 #x2000 "ltxt/ltxt-v1.08.bin"))
         ("ltxt_27c64" "27C64" (:linear #xFE000 #x2000 "ltxt/27c64.bin"))))

(defpc "xi8088" "[8088] Xi8088"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa :isa16 :ps2-ports)
  :ram (64 1024 64) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x400CF0
  :devices (:nvr-at :xi8088 :fdc-at :port-6x-xi8088 :sst-flash-39sf010)
  :bios ((nil nil (:linear #xF0000 #x10000 "xi8088/bios-xi8088.bin"))))

(defpc "znic" "[8088] Z-NIX PC-1600"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "znic/ibmzen.rom"))))

(defpc "zdsz151" "[8088] Zenith Data Systems Z-151"
  :type :8088 :cpu (:8088)
  :clock (4772728 4772728)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :flags (:zenith)
  :kbc (:kbc-xt-zenith)
  :devices (:zenith-scratchpad :fdc-xt)
  :bios ((nil nil (:linear #xFC000 #x8000 "zdsz151/444-229-18.bin") (:aux-linear #xF8000 #x4000 "zdsz151/444-260-18.bin")))
  :aliases ("Zenith Data Systems Z-152" "Zenith Data Systems Z-161"))

(defpc "zdsz159" "[8088] Zenith Data Systems Z-159"
  :type :8088 :cpu (:8088)
  :chipset :discrete :bus (:isa)
  :ram (128 640 64) :nvram 0
  :flags (:zenith)
  :kbc (:kbc-xt-zenith)
  :devices (:zenith-scratchpad :fdc-xt-tandy :lpt-port)
  :bios ((nil nil (:linear #xF8000 #x8000 "zdsz159/z159m v2.9e.10d"))))

(defpc "zdsupers" "[8088] Zenith Data Systems Z-184"
  :type :8088 :cpu (:8088)
  :clock (4772728 8000000)
  :chipset :discrete :bus (:isa)
  :ram (128 640 128) :nvram 0
  :flags (:video :video-only :zenith)
  :kbc (:kbc-xt-zenith)
  :video :v6355d
  :devices (:zenith-scratchpad :fdc-xt :lpt-port :ns8250 :rp5c01a-zenith)
  :bios ((nil nil (:linear #xF8000 #x8000 "zdsupers/z184m v3.1d.10d")))
  :aliases ("Zenith Data Systems SupersPort"))

(defpc "p3120" "[GC100A] Philips P3120"
  :type :8088 :cpu (:8088)
  :chipset :gc100a :bus (:isa)
  :ram (256 768 256) :nvram 0
  :flags (:xta)
  :kbc (:kbc-pc)
  :devices (:philips :xta-hd20 :gc100a :fdc-at)
  :bios ((nil nil (:linear #xF8000 #x8000 "p3120/philips_p3120.bin"))))

(defpc "v20xt" "[V20] Peter Kohlmann PC-XT"
  :type :8088 :cpu (:8088)
  :not-cpu (:cpu-8088)
  :chipset :discrete :bus (:isa)
  :ram (64 640 64) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:linear #xFE000 #x2000 "v20xt/V20XTBios.bin"))))

(defpc "tuliptc8" "[V20] Tulip PC Compact 2"
  :type :8088 :cpu (:8088)
  :not-cpu (:cpu-8088)
  :chipset :discrete :bus (:isa)
  :ram (640 640 640) :nvram 64
  :kbc (:kbc-xtclone)
  :devices (:nvr-at :kbc-xt-fe2010 :fdc-at)
  :bios ((nil nil (:linear #xFC000 #x4000 "tuliptc8/tulip-bios_xt_compact_2.bin")))
  :aliases ("Tulip TC8"))

(defpc "pc1512" "[8086] Amstrad PC1512"
  :type :8086 :cpu (:8086)
  :clock (8000000 8000000)
  :chipset :proprietary :bus (:isa)
  :ram (512 640 128) :nvram 64
  :flags (:video :video-only :keyboard :mouse)
  :video :vid-1512
  :devices (:nvr-at :lpt-port)
  :bios ((nil nil (:interleaved #xFC000 #x4000 "pc1512/40044" "pc1512/40043"))))

(defpc "pc1640" "[8086] Amstrad PC1640"
  :type :8086 :cpu (:8086)
  :clock (0 10000000)
  :chipset :proprietary :bus (:isa)
  :ram (640 640 640) :nvram 64
  :flags (:video :keyboard :mouse)
  :video :vid-1640
  :devices (:nvr-at :lpt-port)
  :bios ((nil nil (:interleaved #xFC000 #x4000 "pc1640/40044.v3" "pc1640/40043.v3"))))

(defpc "pc2086" "[8086] Amstrad PC2086"
  :type :8086 :cpu (:8086)
  :clock (0 10000000)
  :chipset :proprietary :bus (:isa)
  :ram (640 640 640) :nvram 64
  :flags (:video :video-only :keyboard :mouse)
  :video :vid-pc2086
  :devices (:nvr-at :lpt-port)
  :bios ((nil nil (:interleavedr #xFC000 #x10000 "pc2086/40179.ic129" "pc2086/40180.ic132"))))

(defpc "pc3086" "[8086] Amstrad PC3086"
  :type :8086 :cpu (:8086)
  :clock (0 10000000)
  :chipset :proprietary :bus (:isa)
  :ram (640 640 640) :nvram 64
  :flags (:video :video-only :keyboard :mouse :xta)
  :video :vid-pc3086
  :devices (:nvr-at :lpt-port)
  :bios ((nil nil (:linearr #xFC000 #x10000 "pc3086/fc00.bin"))))

(defpc "pc5086" "[8086] Amstrad PC5086"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa :ps2-ports)
  :ram (512 640 128) :nvram 64
  :flags (:xta)
  :kbc (:kbc-xt)
  :devices (:nvr-at :ct-82c100 :f82c710-pc5086)
  :bios ((nil nil (:linear #xF0000 #x10000 "pc5086/sys_rom.bin"))))

(defpc "pc200" "[8086] Amstrad PC20(0)"
  :type :8086 :cpu (:8086)
  :clock (0 10000000)
  :chipset :proprietary :bus (:isa)
  :ram (512 640 128) :nvram 64
  :flags (:video :keyboard :mouse)
  :video :vid-200
  :devices (:nvr-at :lpt-port)
  :bios ((nil nil (:interleaved #xFC000 #x4000 "pc200/pc20v2.1" "pc200/pc20v2.0"))))

(defpc "ppc512" "[8086] Amstrad PPC512/640"
  :type :8086 :cpu (:8086)
  :clock (0 10000000)
  :chipset :proprietary :bus (:isa)
  :ram (512 640 128) :nvram 64
  :flags (:video :keyboard :mouse)
  :video :vid-ppc512
  :devices (:nvr-at :lpt-port)
  :bios ((nil nil (:interleaved #xFC000 #x4000 "ppc512/40107.v2" "ppc512/40108.v2"))))

(defpc "deskpro" "[8086] Compaq Deskpro"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (128 640 128) :nvram 0
  :kbc (:kbc-xt-compaq)
  :devices (:fdc-xt :lpt-port)
  :bios ((nil nil (:linear #xFE000 #x2000 "deskpro/Compaq - BIOS - Revision J - 106265-002.bin"))))

(defpc "elt" "[8086] Epson Equity LT"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (640 640 640) :nvram 64
  :flags (:video)
  :kbc (:kbc-xt)
  :devices (:nvr-at :fdc-xt :cga)
  :bios ((nil nil (:interleavedr #xFC000 #x10000 "elt/HLO-B2.rom" "elt/HLO-A2.rom"))))

(defpc "ibm5550" "[8086] IBM Multistation 5550"
  :type :8086 :cpu (:8086)
  :clock (8000000 8000000) :not-cpu (:cpu-v30)
  :chipset :proprietary :bus (:isa)
  :ram (256 640 128) :nvram 16
  :flags (:video :video-only :keyboard :mouse :fdc :japanese)
  :devices (:fdc-xt-5550 :kbc-epoch :i8253 :ibm5550 :lpt-port :ns8250)
  :bios ((nil nil (:linear #xFC000 #x4000 "ibm5550/ipl5550.rom"))))

(defpc "ibmps2_m25" "[8086] IBM PS/2 model 25"
  :type :8086 :cpu (:8086)
  :clock (8000000 8000000)
  :chipset :proprietary :bus (:isa :ps2-ports)
  :ram (512 640 128) :nvram 0
  :flags (:video :xta)
  :kbc (:kbc-ps2-m25) :kbc-p1 #x4F0
  :video :mcga
  :devices (:ns8250 :lpt-port :fdc-ps2 :ps2-m25-hdc :ibmps2m30-rtc)
  :bios (("ibmps2_m25_type1" "IBM PS/2 BIOS - Revision 06/26/87 (Planar Type 1)" (:interleaved #xF0000 #x10000 "ibmps2_m25/00F2092.BIN" "ibmps2_m25/00F2093.BIN"))
         ("ibmps2_m25_type2" "IBM PS/2 BIOS - Revision 06/26/87 (Planar Type 2)" (:interleaved #xF0000 #x10000 "ibmps2_m25/00F2122.BIN" "ibmps2_m25/00F2123.BIN"))))

(defpc "ibmps2_m30" "[8086] IBM PS/2 model 30"
  :type :8086 :cpu (:8086)
  :clock (8000000 8000000)
  :chipset :proprietary :bus (:isa :ps2-ports)
  :ram (640 640 640) :nvram 0
  :flags (:video :xta)
  :kbc (:kbc-ps2-m25) :kbc-p1 #x4F0
  :video :mcga
  :devices (:ns8250 :lpt-port :fdc-ps2 :ps2-m25-hdc :ibmps2m30-rtc)
  :bios (("ibmps2_m30_rev0" "IBM PS/2 BIOS - Revision 0 (09/02/86, slashed 0 font)" (:interleaved #xF0000 #x10000 "ibmps2_m30/68X1687.BIN" "ibmps2_m30/68X1627.BIN"))
         ("ibmps2_m30_rev1" "IBM PS/2 BIOS - Revision 1 (12/12/86)" (:interleaved #xF0000 #x10000 "ibmps2_m30/61X8938.BIN" "ibmps2_m30/61X8937.BIN"))
         ("ibmps2_m30_rev2" "IBM PS/2 BIOS - Revision 2 (02/05/87)" (:interleaved #xF0000 #x10000 "ibmps2_m30/61X8940.BIN" "ibmps2_m30/61X8939.BIN"))
         ("ibmps2_m30_rev4" "IBM PS/2 BIOS - Revision 4 (01/31/89)" (:interleaved #xF0000 #x10000 "ibmps2_m30/33F4498.BIN" "ibmps2_m30/33F4499.BIN"))))

(defpc "ibm7690" "[8086] IBM 7690 Clinical Workstation"
  :type :8086 :cpu (:8086)
  :clock (8000000 8000000)
  :chipset :proprietary :bus (:isa :ps2-ports)
  :ram (640 640 640) :nvram 0
  :flags (:video :xta)
  :kbc (:kbc-ps2-m25) :kbc-p1 #x4F0
  :video :ibm7690-video
  :devices (:ns8250 :lpt-port :fdc-ps2 :ps2-m25-hdc :mouse-ibm7690-touch :ibmps2m30-rtc)
  :bios (("ibmps2_m30_rev4" "IBM PS/2 BIOS - Revision 4 (01/31/89)" (:interleaved #xF0000 #x10000 "ibmps2_m30/33F4498.BIN" "ibmps2_m30/33F4499.BIN"))))

(defpc "maz1016" "[8086] Mazovia 1016"
  :type :8086 :cpu (:8086-mazovia)
  :chipset :discrete :bus (:isa)
  :ram (256 640 384) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:interleaved #xFC000 #xC000 "maz1016/e1.bin" "maz1016/e4.bin") (:aux-interleaved #xF8000 #x4000 "maz1016/e2.bin" "maz1016/e5.bin") (:aux-interleaved #xF4000 #x4000 "maz1016/e3.bin" "maz1016/e6b.bin"))))

(defpc "m24" "[8086] Olivetti M24"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (128 640 128) :nvram 16
  :flags (:video :keyboard :mouse :mfm)
  :video :ogc-m24
  :devices (:fdc-xt :m24-kbd :st506-xt-wd1002a-wx1-nobios)
  :bios ((nil nil (:interleaved #xFC000 #x4000 "m24/olivetti_m24_bios_version_1.44_low_even.bin" "m24/olivetti_m24_bios_version_1.44_high_odd.bin")))
  :aliases ("Olivetti M21" "Olivetti M24SP" "AT&T PC 6300"))

(defpc "m240" "[8086] Olivetti M240"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (128 640 128) :nvram 16
  :flags (:keyboard :mfm)
  :devices (:m24-kbd :fdc-at :st506-xt-wd1002a-wx1-nobios)
  :bios ((nil nil (:interleaved #xF8000 #x8000 "m240/olivetti_m240_pchm_2.12_low.bin" "m240/olivetti_m240_pchl_2.12_high.bin")))
  :aliases ("AT&T PC 6300 WGS"))

(defpc "iskra3104" "[8086] Schetmash Iskra-3104"
  :type :8086 :cpu (:8086)
  :chipset :discrete :bus (:isa)
  :ram (128 640 128) :nvram 0
  :kbc (:kbc-xtclone)
  :devices (:fdc-xt)
  :bios ((nil nil (:interleaved #xFC000 #x4000 "iskra3104/198.bin" "iskra3104/199.bin"))))

(defpc "tandy1000sl2" "[8086] Tandy 1000 SL/2"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (512 768 128) :nvram 0
  :flags (:video :video-only :keyboard :sound)
  :video :tandy-1000sl-video
  :sound :pssj
  :devices (:kbc-tandy :fdc-xt-tandy)
  :bios ((nil nil (:interleaved #xF0000 #x10000 :at #x18000 "tandy1000sl2/8079047.hu1" "tandy1000sl2/8079048.hu2"))))

(defpc "t1200" "[8086] Toshiba T1200"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (1024 2048 1024) :nvram 64
  :flags (:video :keyboard :mfm)
  :kbc (:kbc-xt-t1x00)
  :video :t1200-video
  :devices (:fdc-xt-t1x00 :st506-xt-toshiba-t1200)
  :bios ((nil nil (:linear #xF8000 #x8000 "t1200/t1200_019e.ic15.bin"))))

(defpc "v86p" "[8086] Victor V86P"
  :type :8086 :cpu (:8086)
  :chipset :proprietary :bus (:isa)
  :ram (512 1024 128) :nvram 128
  :flags (:video :keyboard :mfm)
  :kbc (:kbc-xt)
  :devices (:ct-82c100 :f82c606 :fdc-xt :f82c425-video :st506-xt-victor-v86p)
  :bios (("v86p" "AwardBIOS S3.1 - Revision 12/20/89" (:interleavedr #xF8000 #x10000 "v86p/INTEL8086AWD_BIOS_S3.1_V86P_122089_Even.rom" "v86p/INTEL8086AWD_BIOS_S3.1_V86P_122089_Odd.rom"))
         ("v86p_090489" "AwardBIOS S3.1 - Revision 09/04/89" (:interleavedr #xF8000 #x10000 "v86p/INTEL8086AWD_BIOS_S3.1_V86P_090489_Even.rom" "v86p/INTEL8086AWD_BIOS_S3.1_V86P_090489_Odd.rom"))
         ("v86p_jvernet" "AwardBIOS S3.1 - Revision 09/04/89 (alternate)" )))

(defpc "lxt3" "[8086] VTech Laser XT3"
  :type :8086 :cpu (:8086-vtech)
  :chipset :discrete :bus (:isa)
  :ram (512 640 64) :nvram 0
  :kbc (:kbc-xt-lxt3)
  :devices (:fdc-xt :lxt3)
  :bios ((nil nil (:linear #xFE000 #x2000 "lxt3/27c64d.bin"))))

(defpc "ibm3477" "[80186] IBM Multistation 3477-S"
  :type :186 :cpu (:186)
  :clock (12000000 12000000)
  :chipset :proprietary :bus (:isa :ps2-ports)
  :ram (640 640 640) :nvram 16
  :flags (:no-fpu-socket :video :video-only :keyboard :fdc :ps2-kbc)
  :kbc (:kbc-at)
  :devices (:fdc-xt-5550 :i8253 :ibm3477 :lpt-port :i8018x-pcb)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ibm3477/23F1930.BIN" "ibm3477/23F1931.BIN"))))

(defpc "tandy2000" "[80186] Tandy 2000"
  :type :186 :cpu (:186)
  :clock (8000000 0)
  :chipset :proprietary :bus (:isa)
  :ram (128 768 128) :nvram 16
  :flags (:video :video-only :keyboard :mouse :mfm)
  :video :tandy-2000-video
  :devices (:fdc-tandy2k :st506-wd1010 :tandy-clkmouse :i8253-ext-io :i8251 :i8255 :i8018x-pcb)
  :bios (("tandy2000_020000" "Tandy 2000 BIOS - Revision 02.00.00 (1984)" (:linear #xFE000 #x2000 "tandy2000/rev2_fc000_fe000.img"))
         ("tandy2000_010000" "Tandy 2000 BIOS - Revision 01.00.00 (1983)" (:linear #xFE000 #x2000 "tandy2000/rev1_fc000_fe000.img")))
  :aliases ("Tandy 2000 HD"))

(defpc "ibmat" "[ISA] IBM AT"
  :type :286 :cpu (:286)
  :clock (6000000 8000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 512 256) :nvram 64
  :kbc (:kbc-at-upi42) :kbc-rom "KBC_UPI42_ROM_IBM_1983" :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios (("ibm5170_111585_alt" "IBM BIOS - Revision 61X926x (11/15/85, EPROM)" (:interleaved #xF0000 #x10000 "ibmat/BIOS_5170_15NOV85_U27_61X9266.BIN" "ibmat/BIOS_5170_15NOV85_U47_61X9265.BIN"))
         ("ibm5170_111585" "IBM BIOS - Revision 62X082x (11/15/85, masked)" (:interleaved #xF0000 #x10000 "ibmat/BIOS_5170_15NOV85_U27.BIN" "ibmat/BIOS_5170_15NOV85_U47.BIN"))
         ("ibm5170_061085" "IBM BIOS - Revision 648009x (06/10/85, masked)" (:interleaved #xF0000 #x10000 "ibmat/BIOS_5170_10JUN85_U27.BIN" "ibmat/BIOS_5170_10JUN85_U47.BIN"))
         ("ibm5170_011084" "IBM BIOS - Revision 618102x (01/10/84, masked)" (:interleaved #xF0000 #x10000 "ibmat/BIOS_5170_10JAN84_U27.BIN" "ibmat/BIOS_5170_10JAN84_U47.BIN"))
         ("diag_supersoft" "Supersoft Diagnostics" (:interleaved #xF0000 #x10000 "diagnostic/5170_EVEN_LOW_U27_27256.bin" "diagnostic/5170_ODD_HIGH_U47_27256.bin"))))

(defpc "ibmps1es" "[ISA] IBM PS/1 model 2011"
  :type :286 :cpu (:286)
  :clock (10000000 10000000)
  :chipset :proprietary :bus (:isa :isa16 :ps2-ports)
  :ram (512 2560 512) :nvram 64
  :flags (:video :video-only :sound :xta)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :sound :ps1snd
  :devices (:nvr-at :ns16450 :lpt-port :fdc-ps2 :ps1-hdc :ps1vga)
  :bios (("english_us" "English (US)" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/FC0000_US.BIN"))
         ("english_uk" "English (UK)" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_UK.BIN"))
         ("english_ca" "English (Canada)" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_CA.BIN"))
         ("portuguese" "Portuguese" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_PT.BIN"))
         ("swedish" "Swedish" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_SE.BIN"))
         ("dutch" "Dutch" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_NL.BIN"))
         ("french" "French" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_FR.BIN"))
         ("german" "German" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_DE.BIN"))
         ("italian" "Italian" (:linear #xE0000 #x20000 :at #x20000 "ibmps1es/F80000_IT.BIN"))
         ("spanish" "Spanish" (:linear #xE0000 #x20000 :at #x60000 "ibmps1es/F80000_ES.BIN"))))

(defpc "ibmps2_m30_286" "[ISA] IBM PS/2 model 30-286"
  :type :286 :cpu (:286 :386slc-ibm :486slc-ibm)
  :clock (10000000 0)
  :chipset :proprietary :bus (:isa :isa16 :ps2-ports)
  :ram (512 4096 512) :nvram 128
  :flags (:video :xta)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :devices (:nvr-at :port-6x-ps2 :ns16450 :lpt-port :port-92 :fdc-ps2 :ps1-hdc :ps1vga)
  :bios (("ibmps2_m30_286" "IBM PS/2 BIOS - Revision 2 (06/28/89)" (:linear #xE0000 #x20000 "ibmps2_m30_286/33f5381a.bin"))
         ("ibmps2_m30_286_rev0" "IBM PS/2 BIOS - Revision 0 (08/25/88)" (:linear #xE0000 #x20000 "ibmps2_m30_286/27F4092.BIN")))
  :aliases ("IBM PS/2 model 25-286"))

(defpc "ibmxt286" "[ISA] IBM XT model 286"
  :type :286 :cpu (:286)
  :clock (6000000 6000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 640 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ibmxt286/bios_5162_21apr86_u34_78x7460_27256.bin" "ibmxt286/bios_5162_21apr86_u35_78x7461_27256.bin"))))

(defpc "cmdpc30" "[ISA] Commodore PC-30 III"
  :type :286 :cpu (:286)
  :clock (10000000 12500000)
  :chipset :proprietary :bus (:isa :isa16)
  :ram (384 1024 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :cbm-io)
  :bios ((nil nil (:interleaved #xF8000 #x8000 "cmdpc30/commodore pc 30 iii even.bin" "cmdpc30/commodore pc 30 iii odd.bin")))
  :aliases ("Commodore Colt286"))

(defpc "portableii" "[ISA] Compaq Portable II"
  :type :286 :cpu (:286)
  :clock (6000000 8000000)
  :chipset :proprietary :bus (:isa :isa16)
  :ram (256 640 128) :nvram 128
  :flags (:keyboard)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :compaq)
  :bios ((nil nil (:interleavedr #xF8000 #x10000 "portableii/109740-001.rom" "portableii/109739-001.rom"))))

(defpc "portableiii" "[ISA] Compaq Portable III"
  :type :286 :cpu (:286)
  :clock (8000000 12500000)
  :chipset :proprietary :bus (:isa :isa16)
  :ram (256 6784 128) :nvram 128
  :flags (:video :keyboard :ide-pri :ide-internal)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :video :compaq-plasma
  :devices (:nvr-at :fdc-at :ide-isa :compaq)
  :bios ((nil nil (:linearr #xF8000 #x10000 "portableiii/K Combined.bin"))))

(defpc "vaxmate" "[ISA] DEC VAXmate"
  :type :286 :cpu (:286)
  :clock (8000000 0)
  :chipset :discrete :bus (:isa :isa16)
  :ram (1024 3072 2048) :nvram 64
  :flags (:video :keyboard :mouse :nic-pri :mfm)
  :kbc (:kbc-at :kbc-ven-dec-lk250)
  :video :vaxmate-video
  :net :lance-vaxmate
  :devices (:nvr-at :fdc-at :st506-at-wd1003 :ns8250 :ns8250 :ns8250 (:scn2661c #xFF) :vaxmate-mouse)
  :bios (("vaxmate_073186" "DEC VAXmate BIOS - Revision 07/31/86" (:interleaved #xF0000 #x10000 "vaxmate/23-200e6.bin" "vaxmate/23-200e6.bin"))
         ("vaxmate_051887" "DEC VAXmate BIOS - Revision 05/18/87" (:interleaved #xF0000 #x10000 "vaxmate/310E6ROM.BIN" "vaxmate/310E6ROM.BIN")))
  :aliases ("DEC PC500" "DEC PC550"))

(defpc "ft286" "[ISA] Flying Triumph FT-286"
  :type :286 :cpu (:286)
  :clock (8000000 0)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 64
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ft286/286-Access methods-ROM2.BIN" "ft286/286-Access methods-ROM4.BIN")))
  :aliases ("FTC FT-286" "Access Methods AT clone"))

(defpc "grid1520" "[ISA] GRiD GRiDCASE 1520"
  :type :286 :cpu (:286)
  :clock (6000000 10000000)
  :chipset :proprietary :bus (:isa :isa16)
  :ram (256 8192 128) :nvram 128
  :flags (:keyboard :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :fdc-at :grid1520)
  :bios ((nil nil (:linear #xF8000 #x8000 "grid1520/grid1520_891025.rom"))))

(defpc "pc900" "[ISA] Multitech PC-900"
  :type :286 :cpu (:286)
  :clock (6000000 10000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 64
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios (("pc900" "AwardBIOS - Revision V2.07A (Commodore)" (:linear #xF8000 #x8000 "pc900/mpf_pc900_v207a.bin"))
         ("pc900_v207a_xc" "AwardBIOS - Revision V2.07A.XC (Commodore)" (:linear #xF8000 #x8000 "pc900/cbm_pc40_v207a_xc.bin"))
         ("pc900_v207b" "AwardBIOS - Revision V2.07B" (:linear #xF8000 #x8000 "pc900/mpf_pc900_v207b.bin"))
         ("pc900_v301b" "AwardBIOS - Revision V3.01B" (:linear #xF8000 #x8000 "pc900/cbm_pc40_v301b.bin")))
  :aliases ("Commodore PC 40" "Commodore PC-900-II" "NBI 4200"))

(defpc "mr286" "[ISA] MR BIOS 286 clone"
  :type :286 :cpu (:286)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 16384 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "mr286/V000B200-1" "mr286/V000B200-2"))))

(defpc "pc8" "[ISA] NCR PC8"
  :type :286 :cpu (:286)
  :clock (6000000 8000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 640 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-ncr) :kbc-p1 #x4DF
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "pc8/ncr_35117_u127_vers.4-2.bin" "pc8/ncr_35116_u113_vers.4-2.bin")))
  :aliases ("NCR 810" "NCR 710" "NCR 3390" "NCR 3392"))

(defpc "m290" "[ISA] Olivetti M290 (1984)"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :proprietary :bus (:isa :isa16)
  :ram (256 2048 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-olivetti) :kbc-p1 #x4F0
  :devices (:nvr-at :olivetti-eva :port-6x-olivetti :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "m290/m290_pep3_1.25.bin")))
  :aliases ("AT&T 6286 WGS"))

(defpc "pb286" "[ISA] Packard Bell PB286"
  :type :286 :cpu (:286)
  :clock (10000000 12500000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 64
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "pb286/LB_V332P.BIN" "pb286/HB_V332P.BIN")))
  :aliases ("Packard Bell IS/VT286"))

(defpc "ibmatpx" "[ISA] Phoenix AT clone"
  :type :286 :cpu (:286)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 16384 128) :nvram 64
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ibmatpx/BIOS ROM - PhoenixBIOS A286 - Version 1.01 - Even.bin" "ibmatpx/BIOS ROM - PhoenixBIOS A286 - Version 1.01 - Odd.bin"))))

(defpc "ibmatquadtel" "[ISA] Quadtel AT clone"
  :type :286 :cpu (:286)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 16384 128) :nvram 64
  :kbc (:kbc-at :kbc-ven-quadtel) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ibmatquadtel/BIOS_30MAR90_U27_QUADTEL_ENH_286_BIOS_3.05.01_27256.BIN" "ibmatquadtel/BIOS_30MAR90_U47_QUADTEL_ENH_286_BIOS_3.05.01_27256.BIN"))))

(defpc "mbc17" "[ISA] Sanyo MBC-17PLUS"
  :type :286 :cpu (:286)
  :clock (8000000 12500000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :sanyo :fdc-at)
  :bios ((nil nil (:interleaved #xF8000 #x8000 "mbc17/SAT200C_U45EVEN_FB3H2.bin" "mbc17/SAT200C_U44ODD_FB3J2.bin"))))

(defpc "ax286" "[ISA] Sharp AX286D"
  :type :286 :cpu (:286)
  :clock (8000000 12500000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 16384 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x10500) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :fdc-at)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ax286/AM27C512@DIP28_even.BIN" "ax286/AM27C512@DIP28_odd.BIN"))))

(defpc "siemens" "[ISA] Siemens PCD-2L"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 16384 128) :nvram 64
  :kbc (:kbc-at :kbc-ven-siemens) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "siemens/286BIOS.BIN"))))

(defpc "t3100e" "[ISA] Toshiba T3100e"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :proprietary :bus (:isa :isa16)
  :ram (1024 5120 256) :nvram 64
  :flags (:video :video-only :keyboard :ide-pri)
  :kbc (:kbc-at :kbc-ven-toshiba) :kbc-p1 #xBFFF
  :devices (:nvr-at :ide-isa :fdc-at :t3100e)
  :bios ((nil nil (:linear #xF0000 #x10000 "t3100e/t3100e.rom"))))

(defpc "ibmatami" "[ISA] Trangg Bow Unknown 286"
  :type :286 :cpu (:286)
  :chipset :discrete :bus (:isa :isa16)
  :ram (256 16384 128) :nvram 64
  :kbc (:kbc-at :kbc-ven-ami #x3800) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ibmatami/BIOS_5170_30APR89_U27_AMI_27256.BIN" "ibmatami/BIOS_5170_30APR89_U47_AMI_27256.BIN"))))

(defpc "dells200" "[C&T PC/AT] Dell System 200"
  :type :286 :cpu (:286)
  :clock (6000000 12500000)
  :chipset :ct-at :bus (:isa :isa16)
  :ram (640 14336 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8220 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "dells200/dellL200256_LO_@DIP28.BIN" "dells200/Dell200256_HI_@DIP28.BIN"))))

(defpc "ftbaby286" "[C&T PC/AT] Flying Triumph BABY-286"
  :type :286 :cpu (:286)
  :clock (6000000 12500000)
  :chipset :ct-at :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8220 :fdc-at)
  :bios ((nil nil (:interleaved #xF8000 #x8000 "ftbaby286/AMI286_u17.bin" "ftbaby286/AMI286_u18.bin")))
  :aliases ("FTC BABY-286 VER 8.0" "Access Methods 286 clone"))

(defpc "super286c" "[C&T PC/AT] Hyundai Super-286C"
  :type :286 :cpu (:286)
  :clock (10000000 10000000)
  :chipset :ct-at :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-award #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :cs8220)
  :bios ((nil nil (:linear #xF0000 #x10000 "super286c/hyundai_award286.bin"))))

(defpc "at122" "[C&T PC/AT] PC's Limited 28608L"
  :type :286 :cpu (:286)
  :clock (10000000 10000000)
  :chipset :ct-at :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8220 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "at122/FINAL.BIN")))
  :aliases ("Dell 28608L" "AT122"))

(defpc "tuliptc7" "[C&T PC/AT] Tulip AT Compact"
  :type :286 :cpu (:286)
  :clock (10000000 10000000)
  :chipset :ct-at :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8220 :fdc-at)
  :bios ((nil nil (:interleavedr #xF8000 #x10000 "tuliptc7/tc7be.bin" "tuliptc7/tc7bo.bin"))))

(defpc "wellamerastar" "[C&T PC/AT] Wells American A*Star"
  :type :286 :cpu (:286)
  :clock (8000000 14000000)
  :chipset :ct-at :bus (:isa :isa16)
  :ram (256 1024 128) :nvram 64
  :kbc (:kbc-at :kbc-ven-chips #xA600) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8220 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "wellamerastar/W_3.031_L.BIN" "wellamerastar/W_3.031_H.BIN"))))

(defpc "quadt286" "[GC103] Quadtel 286 clone"
  :type :286 :cpu (:286)
  :chipset :gc103 :bus (:isa :isa16)
  :ram (256 8192 256) :nvram 128
  :flags (:softfloat-only)
  :kbc (:kbc-at :kbc-ven-quadtel) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :headland-gc10x)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "quadt286/QUADT89L.ROM" "quadt286/QUADT89H.ROM"))))

(defpc "tg286m" "[GC103] TriGem VULCAN-II"
  :type :286 :cpu (:286)
  :clock (16000000 16000000)
  :chipset :gc103 :bus (:isa :isa16)
  :ram (256 8192 256) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4200) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :fdc-at :headland-gc113)
  :bios ((nil nil (:linear #xF0000 #x20000 "tg286m/ami.bin")))
  :aliases ("TriGem TG286M"))

(defpc "ibm5535" "[Multistation] IBM Multistation 5535-M"
  :type :286 :cpu (:286)
  :clock (10000000 10000000)
  :chipset :proprietary :bus (:isa)
  :ram (1024 2048 1024) :nvram 16
  :flags (:video :video-only :keyboard :mouse :fdc)
  :devices (:fdc-xt-5550 :kbc-epoch :i8253 :ibm5535 :lpt-port :ns8250)
  :bios ((nil nil (:interleaved #xF8000 #x8000 "ibm5535/94X1301.BIN" "ibm5535/94X1302.BIN"))))

(defpc "px286" "[NEAT] Arche AMA-2010"
  :type :286 :cpu (:286)
  :clock (12500000 16000000)
  :chipset :neat :bus (:isa :isa16)
  :ram (256 8192 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-phoenix #x10500) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :neat)
  :bios ((nil nil (:linear #xF0000 #x10000 "px286/KENITEC.BIN"))))

(defpc "ataripc4" "[NEAT] Atari PC4"
  :type :286 :cpu (:286)
  :clock (12500000 16000000)
  :chipset :neat :bus (:isa :isa16)
  :ram (256 8192 128) :nvram 128
  :flags (:fdc)
  :kbc (:kbc-at :kbc-ven-chips #xA600) :kbc-p1 #x4F0
  :devices (:nvr-at :neat :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ataripc4/AMI_PC4X_1.7_EVEN.BIN" "ataripc4/AMI_PC4X_1.7_ODD.BIN"))))

(defpc "ami286" "[NEAT] DataExpert 286"
  :type :286 :cpu (:286)
  :chipset :neat :bus (:isa :isa16)
  :ram (256 8192 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :neat :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "ami286/AMIC206.BIN"))))

(defpc "3302" "[NEAT] NCR 3302"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :neat :bus (:isa :isa16)
  :ram (256 8192 128) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-ncr) :kbc-p1 #x4DF
  :video :paradise-pvga1a-ncr3302
  :devices (:nvr-at :ide-isa :neat :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "3302/f000-flex_drive_test.bin") (:aux-linear #xF8000 #x8000 "3302/f800-setup_ncr3.5-013190.bin"))))

(defpc "n8810m30" "[NEAT] Nixdorf 8810 M30"
  :type :286 :cpu (:286)
  :clock (10000000 10000000)
  :chipset :neat :bus (:isa :isa16)
  :ram (640 640 640) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :neat :fdc-at)
  :bios ((nil nil (:linear #xE0000 #x20000 "n8810m30/at286bios_53889.00.0.17jr.bin"))))

(defpc "pc7286" "[SCAMP] Amstrad PC7286"
  :type :286 :cpu (:286)
  :clock (16000000 16000000)
  :chipset :vlsi-scamp :bus (:isa :isa16 :ps2-ports)
  :ram (1024 16384 512) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :video :gd5401-onboard
  :devices ((:dw90c50 :dw90c50-ide) :vl82c113 :vlsi-scamp)
  :bios ((nil nil (:linear #xE0000 #x20000 "pc7286/PC7286 BIOS (AM27C010@DIP32).BIN")))
  :aliases ("Amstrad VSC286E"))

(defpc "pc5286" "[SCAT] Amstrad PC5286"
  :type :286 :cpu (:286)
  :clock (16000000 16000000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (1024 4096 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :scat-4 :f82c710 :ide-isa)
  :bios ((nil nil (:linear #xF0000 #x10000 "pc5286/PC5286"))))

(defpc "gw286ct" "[SCAT] GW-286CT GEAR"
  :type :286 :cpu (:286)
  :clock (20000000 25000000)
  :chipset :scat :bus (:isa :isa16)
  :ram (512 16384 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-chips #xA600) :kbc-p1 #x4F0
  :devices (:nvr-at :scat-4 :f82c710 :ide-isa)
  :bios ((nil nil (:linear #xF0000 #x20000 "gw286ct/2ctc001.bin"))))

(defpc "gdc212m" "[SCAT] GoldStar GDC-212M"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (512 4096 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:nvr-at :scat :fdc-at :ide-isa)
  :bios ((nil nil (:linear #xF0000 #x10000 "gdc212m/gdc212m_72h.bin"))))

(defpc "award286" "[SCAT] Hyundai Solomon 286KP"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16)
  :ram (640 8192 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :scat :fdc-at :ide-isa)
  :bios ((nil nil (:linear #xF0000 #x20000 "award286/award.bin"))))

(defpc "super286tr" "[SCAT] Hyundai Super-286TR"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16)
  :ram (640 8192 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :scat :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x20000 "super286tr/hyundai_award286.bin"))))

(defpc "drsm35286" "[SCAT] ICL DRS M35/286"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (512 5120 128) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :video :gd5401-onboard
  :devices (:nvr-at :ide-isa (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri) :scat-4)
  :bios ((nil nil (:linear #xF0000 #x10000 "drsm35286/syab04-665821fb81363428830424.bin"))))

(defpc "deskmaster286" "[SCAT] Samsung DeskMaster 286/12"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (512 8192 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:nvr-at :scat :f82c710 :ide-isa)
  :bios ((nil nil (:linear #xF0000 #x20000 "deskmaster286/SAMSUNG-DESKMASTER-28612-ROM.BIN"))))

(defpc "spc4200p" "[SCAT] Samsung SPC-4200P"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (512 8192 128) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :scat :f82c710 :ide-isa)
  :bios ((nil nil (:linear #xF0000 #x20000 "spc4200p/u8.01")))
  :aliases ("Samsung SD620" "Samsung Aladdin 286"))

(defpc "spc4216p" "[SCAT] Samsung SPC-4216P"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (512 5120 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :devices (:nvr-at :scat-4 :f82c710)
  :bios ((nil nil (:interleaved #xF0000 #x20000 "spc4216p/7101.U8" "spc4216p/AC64.U10"))))

(defpc "spc4620p" "[SCAT] Samsung SPC-4620P"
  :type :286 :cpu (:286)
  :clock (16000000 16000000)
  :chipset :scat :bus (:isa :isa16 :ps2-ports)
  :ram (512 8192 128) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :video :ati28800k-spc4620p
  :devices (:nvr-at :scat-4 :f82c710 :ide-isa)
  :bios ((nil nil (:interleaved #xF0000 #x20000 :at #x8000 "spc4620p/31005h.u8" "spc4620p/31005h.u10")))
  :aliases ("Samsung Aladdin 286 Magic+"))

(defpc "senorscat286" "[SCAT] Senor Science Co. SCAT-286-003"
  :type :286 :cpu (:286)
  :clock (12500000 12500000)
  :chipset :scat :bus (:isa :isa16)
  :ram (512 8192 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x3800) :kbc-p1 #x4F0
  :devices (:nvr-at :scat :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "senor286/AMI-DSC2-1115-061390-K8.rom"))))

(defpc "tvis" "[Tandy] Tandy VIS"
  :type :286 :cpu (:286)
  :chipset :proprietary :bus (:ps2-ports)
  :ram (1024 1024 1024) :nvram 128
  :flags (:video :video-only :keyboard :sound)
  :kbc (:kbc-tvis) :kbc-p1 #x4F0
  :sound :sensationaud
  :devices (:port-92 :tvis :tvis-memcard :tvis-vid)
  :bios ((nil nil (:linear #x380000 #x80000 "tvis/p513bk1b.bin")))
  :aliases ("Tandy Memorex Video Information System"))

(defpc "ibmps2_m50" "[MCA] IBM PS/2 model 50"
  :type :286 :cpu (:286 :386slc-ibm :486slc-ibm)
  :clock (10000000 0)
  :chipset :proprietary :bus (:mca :ps2-ports)
  :ram (1024 2048 1024) :nvram 64
  :flags (:video :mfm :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 (:esdi-upgrade #x4) :ps1vga-mca)
  :bios (("ibmps2_m50z" "IBM PS/2 BIOS - Revision 3 (Model 50Z, 04/18/88)" (:interleaved #xF0000 #x20000 "ibmps2_m50/15F8366.BIN" "ibmps2_m50/15F8365.BIN"))
         ("ibmps2_m50" "IBM PS/2 BIOS - Revision 0 (Model 50, 02/13/87)" (:interleaved #xF0000 #x20000 "ibmps2_m50/90x7420.zm13" "ibmps2_m50/90x7429.zm18") (:aux-interleaved #xE0000 #x10000 "ibmps2_m50/90x7423.zm14" "ibmps2_m50/90x7426.zm16"))))

(defpc "ibmps2_m60" "[MCA] IBM PS/2 model 60"
  :type :286 :cpu (:286 :386slc-ibm :486slc-ibm)
  :clock (10000000 0)
  :chipset :proprietary :bus (:mca :ps2-ports)
  :ram (1024 4096 1024) :nvram 64
  :flags (:video)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-2kb :ps1vga-mca)
  :bios ((nil nil (:interleaved #xF0000 #x20000 "ibmps2_m50/90x7420.zm13" "ibmps2_m50/90x7429.zm18") (:aux-interleaved #xE0000 #x10000 "ibmps2_m50/90x7423.zm14" "ibmps2_m50/90x7426.zm16"))))

(defpc "ibmps1_2121" "[ISA] IBM PS/1 model 2121"
  :type :386sx :cpu (:386sx)
  :clock (16000000 20000000)
  :chipset :proprietary :bus (:isa :isa16 :ps2-ports)
  :ram (2048 6144 1024) :nvram 64
  :flags (:video :sound :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :sound :ps1snd
  :devices (:nvr-at :ns16450 :lpt-port :fdc-ps2 :ibm-ps1-2121 :ide-isa)
  :bios (("no_rom_drive" "No ROM drive" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/FC0000.BIN"))
         ("english_us" "English (US)" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/FC0000_US.BIN"))
         ("english_uk" "English (UK)" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/F80000_UK.BIN"))
         ("portuguese" "Portuguese" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/F80000_PT.BIN"))
         ("french" "French" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/F80000_FR.BIN"))
         ("german" "German" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/F80000_DE.BIN"))
         ("italian" "Italian" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/F80000_IT.BIN"))
         ("spanish" "Spanish" (:linear #xE0000 #x20000 :at #x20000 "ibmps1_2121/F80000_ES.BIN"))))

(defpc "pc916sx" "[ISA] NCR PC916SX"
  :type :386sx :cpu (:386sx)
  :clock (16000000 16000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (512 15360 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-ncr) :kbc-p1 #x4DF
  :devices (:nvr-at :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "pc916sx/ncr_386sx_u46-17_7.3.bin" "pc916sx/ncr_386sx_u12-19_7.3.bin"))))

(defpc "quadt386sx" "[ISA] QTC-SXM KT X20T02/HI"
  :type :386sx :cpu (:386sx)
  :clock (16000000 25000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (512 16384 512) :nvram 128
  :kbc (:kbc-at :kbc-ven-quadtel) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :headland-gc10x)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "quadt386sx/QTC-SXM-EVEN-U3-05-07.BIN" "quadt386sx/QTC-SXM-ODD-U3-05-07.BIN"))))

(defpc "pbl300sx" "[ACC 2036] Packard Bell PB300"
  :type :386sx :cpu (:386sx)
  :clock (16000000 20000000)
  :chipset :acc-2036 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 16384 128) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x10500) :kbc-p1 #x4F0
  :video :oti037-pbl300sx
  :devices (:nvr-at :acc2036 (:um866x :um82c862f :um866x-ide-pri))
  :bios (("pbl300sx" "Phoenix ROM BIOS PLUS 1.10 - Revision 19920910" (:linear #xE0000 #x20000 "pbl300sx/pb_l300sx_1992.bin"))
         ("pbl300sx_1991" "Phoenix ROM BIOS PLUS 1.10 - Revision 19910723091302" (:linear #xE0000 #x20000 "pbl300sx/V1.10_1113_910723.bin")))
  :aliases ("Packard Bell PB320"))

(defpc "sbc350a" "[ALi M1217] AAEON SBC-350A"
  :type :386sx :cpu (:386sx)
  :clock (33333333 40000000)
  :chipset :ali-m1217 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1217 :ide-isa (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xF0000 #x10000 "sbc350a/350a.rom"))))

(defpc "arb1374" "[ALi M1217] Acrosser AR-B1374"
  :type :386sx :cpu (:386sx)
  :clock (33333333 40000000)
  :chipset :ali-m1217 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 16384 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1217 :ide-isa (:w83877 :w83877f :w83877-3f0 :w83xx7-ide-pri))
  :bios ((nil nil (:linear #xF0000 #x10000 "arb1374/1374s.rom"))))

(defpc "325ax" "[ALi M1217] Chaintech 3xxAX/AXB"
  :type :386sx :cpu (:386sx)
  :clock (25000000 33333333)
  :chipset :ali-m1217 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x3800) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1217 :fdc-at)
  :bios (("325ax" "AMIBIOS 070791" (:linear #xF0000 #x10000 "325ax/M27C512.BIN"))
         ("mr1217" "MR BIOS V1.41" (:linear #xF0000 #x10000 "325ax/mrbios.BIN")))
  :aliases ("Chaintech 325AX" "Chaintech 333AX" "Chaintech 325AXB" "Chaintech 333AXB"))

(defpc "flytech386" "[ALi M1217] Flytech A36"
  :type :386sx :cpu (:386sx)
  :clock (20000000 40000000)
  :chipset :ali-m1217 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #x4F0
  :video :tvga8900d-onboard
  :devices (:nvr-at :ali1217 :ide-isa (:w837x7 :w83787f :w837x7-key-89 :w83xx7-ide-pri :w837x7-ide-start))
  :bios ((nil nil (:linear #xF0000 #x10000 "flytech386/FLYTECH.BIO"))))

(defpc "acer100t" "[ALi M1409] Acer 100T"
  :type :386sx :cpu (:386sx)
  :clock (16000000 25000000)
  :chipset :ali-m1409 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 16256 128) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-acer) :kbc-p1 #x4008F0
  :video :oti077-acer100t
  :devices (:nvr-at :ide-isa :ali1409 (:pc87310 :pc87310-ali))
  :bios ((nil nil (:linear #xF0000 #x10000 "acer100t/acer386.BIN")))
  :aliases ("Acer 386SX25/N"))

(defpc "ama932j" "[HT18] Arche AMA-932J"
  :type :386sx :cpu (:386sx)
  :clock (25000000 25000000)
  :chipset :ht18 :bus (:isa :isa16)
  :ram (512 8192 128) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :video :oti067-ama932j
  :devices (:nvr-at :ide-isa :headland-ht18b (:pc87310 :pc87310-ali))
  :bios ((nil nil (:linear #xF0000 #x20000 "ama932j/ami.bin"))))

(defpc "tandy1000rsx" "[HT18] Tandy 1000 RSX"
  :type :386sx :cpu (:386sx)
  :clock (25000000 25000000)
  :chipset :ht18 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 9216 512) :nvram 128
  :flags (:video :gameport :sound :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :video :gd5402-onboard
  :sound :pssj-1e0
  :devices (:nvr-at :ide-isa :headland-ht18c :fdc-at)
  :bios ((nil nil (:linear #xE0000 #x20000 "tandy1000rsx/tandy-1000rsx-1-10.00.bin"))))

(defpc "adi386sx" "[Intel 82335] ADI 386SX"
  :type :386sx :cpu (:386sx)
  :clock (16000000 20000000)
  :chipset :intel-82335 :bus (:isa :isa16)
  :ram (512 8192 512) :nvram 128
  :kbc (:kbc-at :kbc-ven-phoenix #x10500) :kbc-p1 #x4F0
  :devices (:nvr-at :intel-82335 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "adi386sx/3iip001l.bin" "adi386sx/3iip001h.bin"))))

(defpc "shuttle386sx" "[Intel 82335] Morse Shuttle 386SX"
  :type :386sx :cpu (:386sx)
  :clock (16000000 16000000)
  :chipset :intel-82335 :bus (:isa :isa16)
  :ram (512 8192 512) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4400) :kbc-p1 #x4F0
  :devices (:nvr-at :intel-82335 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x20000 "shuttle386sx/386-Shuttle386SX-Even.BIN" "shuttle386sx/386-Shuttle386SX-Odd.BIN")))
  :aliases ("Shuttle 386SX"))

(defpc "cmdsl386sx16" "[NEAT] Commodore SL386SX-16"
  :type :386sx :cpu (:386sx)
  :clock (16000000 20000000)
  :chipset :neat :bus (:isa :isa16 :ps2-ports)
  :ram (512 8192 512) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-at :neat :ide-isa :ns16450 :ns16450)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "cmdsl386sx16/cbm-sl386sx-bios-lo-v1.04-390914-04.bin" "cmdsl386sx16/cbm-sl386sx-bios-hi-v1.04-390915-04.bin")))
  :aliases ("DTK PPM-1660C" "DTK PPM-2060C"))

(defpc "dtk386" "[NEAT] DTK PM-1630C"
  :type :386sx :cpu (:386sx)
  :clock (16000000 20000000)
  :chipset :neat :bus (:isa :isa16)
  :ram (512 8192 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :neat :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "dtk386/3cto001.bin"))))

(defpc "me386sx" "[NEAT] Micro Express Inc. 066-3.1-0889"
  :type :386sx :cpu (:386sx)
  :clock (16000000 16000000)
  :chipset :neat :bus (:isa :isa16)
  :ram (512 12288 128) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-award #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :neat :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "me386sx/bios_low_N1.10.20_27C256.bin" "me386sx/bios_hi_N1.10.20_27C256.bin"))))

(defpc "p3345" "[NEAT] Philips P3345"
  :type :386sx :cpu (:386sx)
  :clock (16000000 16000000)
  :chipset :neat :bus (:isa :isa16)
  :ram (512 8192 128) :nvram 0
  :flags (:ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :neat :p82c604 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "p3345/BIOS_EVEN.BIN" "p3345/BIOS_ODD.BIN"))))

(defpc "if386sx" "[NEATsx] OKI if386AX30L"
  :type :386sx :cpu (:386sx)
  :clock (16000000 16000000)
  :chipset :neat-sx :bus (:isa :isa16)
  :ram (1024 4096 1024) :nvram 128
  :flags (:video :video-only :keyboard)
  :kbc (:kbc-at :kbc-ven-phoenix #x10500) :kbc-p1 #x4F0
  :video :if386jega
  :devices (:nvr-at :neat-sx :fdc-at :ns16450)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "if386sx/OKI_IF386SX_odd.bin" "if386sx/OKI_IF386SX_even.bin"))))

(defpc "svc386sxp1" "[OPTi 283] Silicon Valley Computer SVC386SX/P1"
  :type :386sx :cpu (:386sx)
  :clock (33333333 33333333)
  :chipset :opti-283 :bus (:isa :isa16)
  :ram (3072 16384 512) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x3800) :kbc-p1 #x4F0
  :devices (:nvr-at :opti283 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "svc386sxp1/svc-386sx-am27c512dip28-6468c04f09d89320349795.bin"))))

(defpc "awardsx" "[OPTi 291] DTK PPM-3333P"
  :type :386sx :cpu (:386sx)
  :clock (16000000 40000000)
  :chipset :opti-291 :bus (:isa :isa16)
  :ram (1024 16384 512) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :opti291 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "awardsx/Unknown 386SX OPTi291 - Award (original).BIN"))))

(defpc "cmdsl386sx25" "[SCAMP] Commodore SL386SX-25"
  :type :386sx :cpu (:386sx)
  :clock (16000000 33333333)
  :chipset :vlsi-scamp :bus (:isa :isa16 :ps2-ports)
  :ram (1024 16384 512) :nvram 128
  :flags (:video :ide-pri)
  :kbc-p1 #xCF0
  :video :gd5402-onboard-commodore
  :devices (:ide-isa (:pc87310 :pc87310-ali) :vl82c113 :vlsi-scamp)
  :bios ((nil nil (:linear #xF0000 #x10000 "cmdsl386sx25/f000.rom")))
  :aliases ("DTK PPM-2563V"))

(defpc "dataexpert386sx" "[SCAMP] DataExpert VLSI 311 386SX"
  :type :386sx :cpu (:386sx)
  :clock (25000000 25000000)
  :chipset :vlsi-scamp :bus (:isa :isa16)
  :ram (512 16384 512) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4400) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :fdc-at :vlsi-scamp)
  :bios ((nil nil (:linear #xF0000 #x10000 "dataexpert386sx/5e9f20e5ef967717086346.BIN"))))

(defpc "dells333sl" "[SCAMP] Dell System 333s/L"
  :type :386sx :cpu (:386sx)
  :clock (33333333 33333333)
  :chipset :vlsi-scamp :bus (:isa :isa16 :ps2-ports)
  :ram (1024 16384 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x2020
  :video :gd5420-onboard
  :devices (:ide-isa (:pc873xx :pcx73xx-ide-pri :pcx730x-26e) :vl82c113 :vlsi-scamp)
  :bios (("dells333sl" "Phoenix ROM BIOS PLUS 1.10 - Revision A02" (:linear #xE0000 #x40000 "dells333sl/Dell_386SX_30807_UBIOS_B400_VLSI_VL82C311_Cirrus_Logic_GD5420.bin"))
         ("dells333sl_j01" "Phoenix ROM BIOS PLUS 1.10 - Revision J01 (Jostens OEM)" (:linear #xE0000 #x40000 "dells333sl/DELL386.BIN")))
  :aliases ("Jostens System 333s/L"))

(defpc "spc6033p" "[SCAMP] Samsung SPC-60xxP"
  :type :386sx :cpu (:386sx)
  :clock (25000000 33000000)
  :chipset :vlsi-scamp :bus (:isa :isa16 :ps2-ports)
  :ram (1024 16384 512) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :ati28800k-spc6033p
  :devices (:nvr-at :ide-isa :fdc-at :vlsi-scamp)
  :bios ((nil nil (:linear #xF0000 #x10000 :at #x10000 "spc6033p/phoenix.BIN")))
  :aliases ("Samsung Aladdin 386sx" "Samsung TOPMATE 386S/33" "Samsung SPC-6025P" "Samsung SPC-6033P"))

(defpc "kmxc02" "[SCATsx] Kaimei KMX-C-02"
  :type :386sx :cpu (:386sx)
  :clock (16000000 25000000)
  :chipset :scat-sx :bus (:isa :isa16)
  :ram (512 16384 512) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :scat-sx)
  :bios ((nil nil (:linear #xF0000 #x20000 "kmxc02/3ctm005.bin"))))

(defpc "megapc" "[WD76C10] Amstrad MegaPC"
  :type :386sx :cpu (:386sx)
  :clock (25000000 25000000)
  :chipset :wd76c10 :bus (:isa :isa16 :ps2-ports)
  :ram (512 16384 512) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-quadtel) :kbc-p1 #xCF0
  :video :paradise-wd90c11-megapc
  :devices (:wd76c10)
  :bios ((nil nil (:interleaved #xF0000 #x10000 :at #x8000 "megapc/41651-bios lo.u18" "megapc/211253-bios hi.u19")))
  :aliases ("Amstrad PC7386"))

(defpc "ibmps2_m55ls" "[MCA] IBM PS/2 model 55LS"
  :type :386sx :cpu (:386sx)
  :clock (16000000 0)
  :chipset :proprietary :bus (:mca :ps2-ports)
  :ram (1024 8192 1024) :nvram 64
  :flags (:video :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-2kb (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m55ls/84F7048.BIN" "ibmps2_m55ls/84F7047.BIN"))))

(defpc "ibmps2_m55sx" "[MCA] IBM PS/2 model 55SX"
  :type :386sx :cpu (:386sx)
  :clock (16000000 0)
  :chipset :proprietary :bus (:mca :ps2-ports)
  :ram (1024 8192 1024) :nvram 64
  :flags (:video :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m55sx/33f8146.zm41" "ibmps2_m55sx/33f8145.zm40"))))

(defpc "ibmps2_m65sx" "[MCA] IBM PS/2 model 65SX"
  :type :386sx :cpu (:386sx)
  :clock (16000000 0)
  :chipset :proprietary :bus (:mca :ps2-ports)
  :ram (1024 8192 1024) :nvram 64
  :flags (:video)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-2kb (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m65sx/64F3608.BIN" "ibmps2_m65sx/64F3611.BIN"))))

(defpc "ibmps55_m35s" "[MCA] IBM PS/55 model 5535-S"
  :type :386sx :cpu (:386sx)
  :clock (16000000 0)
  :chipset :proprietary :bus (:mca :ps2-ports)
  :ram (2048 8192 1024) :nvram 64
  :flags (:video :esdi :japanese)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-2kb (:esdi-integrated #x2) :paradise-wd90c20-5535s)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps55_m35s/79F1105.BIN" "ibmps55_m35s/79F1106.BIN"))))

(defpc "ts3100" "[i386EX] Technologic Systems TS-3100"
  :type :386ex :cpu (:386ex)
  :clock (25000000 25000000)
  :chipset :discrete :bus (:isa :isa16 :ps2-ports)
  :ram (512 512 0) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-via #x424600)
  :devices (:nvr-at :port-92 (:board-led #x1) (:i386ex :i386ex-sio0 :i386ex-sio1) :ts3x00)
  :bios ((nil nil (:linear #x80000 #x80000 "ts3100/ts3100.bin"))))

(defpc "ts3200" "[i386EX] Technologic Systems TS-3200"
  :type :386ex :cpu (:386ex)
  :clock (25000000 25000000)
  :chipset :discrete :bus (:isa :isa16 :ps2-ports)
  :ram (8192 8192 0) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-via #x424600)
  :devices (:nvr-at :port-92 (:board-led #x1) (:i386ex :i386ex-sio0 :i386ex-sio1) :ts3x00)
  :bios ((nil nil (:linear #x80000 #x80000 "ts3200/ts3200.bin"))))

(defpc "ts3400" "[i386EX] Technologic Systems TS-3400"
  :type :386ex :cpu (:386ex)
  :clock (33333333 33333333)
  :chipset :discrete :bus (:isa :isa16 :ps2-ports)
  :ram (8192 16384 8192) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-via #x424600)
  :devices (:nvr-at :port-92 (:board-led #x1) (:i386ex :i386ex-sio0 :i386ex-sio1) :ts3x00)
  :bios ((nil nil (:linear #x80000 #x80000 "ts3400/ts3400.bin"))))

(defpc "pja511m" "[ALi M6117] Acrosser PJ-A511M"
  :type :m6117 :cpu (:m6117)
  :clock (33333333 40000000)
  :chipset :ali-m6117 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 32768 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at (:fdc37c669 :fdc37c6xx-ide-pri) (:fdc37c669 #x0) :ali6117d :sst-flash-29ee010)
  :bios ((nil nil (:linear #xE0000 #x20000 "pja511m/2006915102435734.rom"))))

(defpc "icop6021" "[ALi M6117] ICOP-6021"
  :type :m6117 :cpu (:m6117)
  :clock (40000000 40000000)
  :chipset :ali-m6117 :bus (:isa :isa16 :ps2-ports)
  :ram (4096 20480 4096) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at (:ali5113 #x3F1) :ali6117d)
  :bios ((nil nil (:linear #xF0000 #x10000 "icop6021/bios.BIN")))
  :aliases ("Hand386" "Pocket 386"))

(defpc "mops386a" "[ALi M6117] JUMPtec MOPS/386A"
  :type :m6117 :cpu (:m6117)
  :clock (40000000 40000000)
  :chipset :ali-m6117 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 8192 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at (:fdc37c669 :fdc37c6xx-ide-pri) :ali6117d (:amd-flash-am29f016d :amd-flag-legacy))
  :bios ((nil nil (:linear #xC0000 #x40000 "mops386a/BIOS.ROM")))
  :aliases ("Kontron MOPS/386A"))

(defpc "prox1332" "[ALi M6117] Protech ProX-1330"
  :type :m6117 :cpu (:m6117)
  :clock (40000000 40000000)
  :chipset :ali-m6117 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 65536 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at (:fdc37c669 :fdc37c6xx-370 :fdc37c6xx-ide-pri) :ali6117d :sst-flash-29ee010)
  :bios ((nil nil (:linear #xE0000 #x20000 "prox1332/D30B3AC1.BIN")))
  :aliases ("Protech ProX-1331" "Protech ProX-1332"))

(defpc "rycleopardlx" "[OPTi 283] RYC Leopard LX"
  :type :486slc :cpu (:486slc-ibm)
  :clock (25000000 33333333)
  :chipset :opti-283 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :opti283 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "rycleopardlx/486-RYC-Leopard-LX.BIN")))
  :aliases ("Alaris Leopard LX" "IBM OPAL LX"))

(defpc "ibmxt_inboard386" "[ISA] IBM XT (Inboard 386/PC)"
  :type :386dx :cpu (:386dx :486bl :486dlc)
  :chipset :discrete :bus (:isa)
  :ram (1024 5120 2048) :nvram 0
  :kbc (:kbc-xt)
  :devices (:fdc-xt :inboard386-xt)
  :bios (("ibm5160_050986" "IBM BIOS - Revision 1501512 (05/09/86)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt86/BIOS_5160_09MAY86_U18_59X7268_62X0890_27256_F800.BIN") (:aux-linear #xF8000 #x6000 "ibmxt86/BIOS_5160_09MAY86_U18_59X7268_62X0890_27256_F800.BIN") (:aux-linear #xF0000 #x2000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN") (:aux-linear #xF2000 #x2000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN") (:aux-linear #xF4000 #x2000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN") (:aux-linear #xF6000 #x2000 "ibmxt86/BIOS_5160_09MAY86_U19_62X0819_68X4370_27256_F000.BIN") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_09MAY86_U18_59X7268_62X0890_27256_F800.BIN"))
         ("ibm5160_011086" "IBM BIOS - Revision 5000026 (01/10/86)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0851_27256_F800.BIN") (:aux-linear #xF8000 #x6000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0851_27256_F800.BIN") (:aux-linear #xF0000 #x2000 "ibmxt86/BIOS_5160_10JAN86_U19_62X0854_27256_F000.BIN") (:aux-linear #xF2000 #x2000 "ibmxt86/BIOS_5160_10JAN86_U19_62X0854_27256_F000.BIN") (:aux-linear #xF4000 #x2000 "ibmxt86/BIOS_5160_10JAN86_U19_62X0854_27256_F000.BIN") (:aux-linear #xF6000 #x2000 "ibmxt86/BIOS_5160_10JAN86_U19_62X0854_27256_F000.BIN") (:aux-linear #xF0000 #x8000 "ibmxt86/BIOS_5160_10JAN86_U18_62X0851_27256_F800.BIN"))
         ("ibm5160_1501512_5000027" "IBM BIOS - Revision 1501512 (11/08/82)" (:linear #xFE000 #x10000 :at #x6000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN") (:aux-linear #xF8000 #x6000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN") (:aux-linear #xF0000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF2000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF4000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF6000 #x2000 "ibmxt/BIOS_5160_08NOV82_U19_5000027.BIN") (:aux-linear #xF0000 #x8000 "ibmxt/BIOS_5160_08NOV82_U18_1501512.BIN"))))

(defpc "deskpro386" "[ISA] Compaq Deskpro 386"
  :type :386dx :cpu (:386dx-deskpro386)
  :clock (16000000 25000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 64
  :kbc (:kbc-at :kbc-ven-compaq) :kbc-p1 #xFC
  :devices (:nvr-at :fdc-at :compaq-386)
  :bios (("deskpro386" "Compaq BIOS - Revision 05/10/88" (:linearr #xF8000 #x10000 "deskpro386/1988-05-10.json.bin"))
         ("deskpro386_09_1986" "Compaq BIOS - Revision 09/04/86" (:linearr #xF8000 #x10000 "deskpro386/1986-09-04-HI.json.bin"))))

(defpc "portableiii386" "[ISA] Compaq Portable III (386)"
  :type :386dx :cpu (:386dx)
  :clock (20000000 20000000)
  :chipset :discrete :bus (:isa :isa16)
  :ram (1024 14336 1024) :nvram 64
  :flags (:video :keyboard :ide-pri :ide-internal)
  :kbc (:kbc-at :kbc-ven-compaq) :kbc-p1 #xFC
  :video :compaq-plasma
  :devices (:nvr-at :fdc-at-compaq :ide-isa :compaq-386)
  :bios ((nil nil (:interleavedr #xF0000 #x20000 "portableiii/copq_porti_386_typ1_even_210mb_6abc.bin" "portableiii/copq_porti_386_typ1_odd_210mb_aa94.bin"))))

(defpc "micronics386px" "[ISA] Micronics 386 I-CACHE (Phoenix BIOS)"
  :type :386dx :cpu (:386dx)
  :clock (20000000 33333333)
  :chipset :discrete :bus (:isa :isa16)
  :ram (512 8192 128) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :port-92 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "micronics386/386-Micronics-09-00021-LO.BIN" "micronics386/386-Micronics-09-00021-HI.BIN")))
  :aliases ("Micronics 09-00021 (Phoenix BIOS)"))

(defpc "micronics386" "[ISA] Micronics 386 I-CACHE (Tandon BIOS)"
  :type :386dx :cpu (:386dx)
  :clock (20000000 33333333)
  :chipset :discrete :bus (:isa :isa16)
  :ram (512 8192 128) :nvram 128
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x4F0
  :devices (:nvr-at :port-92 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "micronics386/386-Micronics-09-00021-EVEN.BIN" "micronics386/386-Micronics-09-00021-ODD.BIN")))
  :aliases ("Micronics 09-00021 (Tandon BIOS)"))

(defpc "acc386" "[ACC 2168] Juko AT046DX3"
  :type :386dx :cpu (:386dx)
  :clock (33333333 33333333)
  :chipset :acc-2168 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :acc2168 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "acc386/acc386.BIN"))))

(defpc "ecs386v" "[ALi M1429] ECS Panda 386V"
  :type :386dx :cpu (:386dx)
  :clock (33333333 40000000)
  :chipset :ali-m1429 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1429 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "ecs386v/PANDA_386V.BIN")))
  :aliases ("ECS AL486V-D" "Daewoo AL486V-D"))

(defpc "ecs386" "[C&T 386/AT] ECS 386/32"
  :type :386dx :cpu (:386dx)
  :clock (16000000 20000000)
  :chipset :ct-386 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x3800) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8230 :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "ecs386/AMI BIOS for ECS-386_32 motherboard - L chip.bin" "ecs386/AMI BIOS for ECS-386_32 motherboard - H chip.bin")))
  :aliases ("Addonics 386/32"))

(defpc "spc6000a" "[C&T 386/AT] Samsung SPC-6000A"
  :type :386dx :cpu (:386dx)
  :clock (20000000 20000000)
  :chipset :ct-386 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-award #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8230 :fdc-at)
  :bios ((nil nil (:interleaved #xF8000 #x8000 "spc6000a/3c80.u27" "spc6000a/9f80.u26")))
  :aliases ("Samsung S800"))

(defpc "tandy4000" "[C&T 386/AT] Tandy 4000"
  :type :386dx :cpu (:386dx)
  :clock (16000000 16000000)
  :chipset :ct-386 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 64
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x4F0
  :devices (:nvr-at :cs8230 :fdc-at)
  :bios ((nil nil (:linear #xF8000 #x8000 "tandy4000/BIOS Tandy 4000 v1.03.01.bin"))))

(defpc "dataexpert386wb" "[OPTi 391] DataExpert 386C"
  :type :386dx :cpu (:386dx)
  :clock (33333333 40000000)
  :chipset :opti-391 :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami :kbc-flag-is-clone #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti391 :fdc-at)
  :bios (("dataexpert386wb" "MR BIOS V1.26" (:linear #xF0000 #x10000 "dataexpert386wb/st0386-wb-ver2-0-618f078c738cb397184464.bin"))
         ("dataexpert386wb_050591" "AMIBIOS 050591" (:linear #xF0000 #x10000 "dataexpert386wb/386-OPTI-386WB-10.BIN"))))

(defpc "award495" "[OPTi 495SLC] U-Board Unknown"
  :type :386dx :cpu (:386dx)
  :clock (33333333 40000000)
  :chipset :opti-495slc :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x4F0
  :devices (:nvr-at :opti495slc :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "award495/opt495s.awa"))))

(defpc "asus3863364k" "[SiS 310] ASUS 386/33-64K"
  :type :386dx :cpu (:386dx)
  :clock (33333333 33333333)
  :chipset :sis-310 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-award #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :rabbit :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "asus3863364k/am27c512dip28-64b53c26be3d8160533563.bin"))))

(defpc "asus386" "[SiS 310] ASUS ISA-386C"
  :type :386dx :cpu (:386dx)
  :clock (33333333 40000000)
  :chipset :sis-310 :bus (:isa :isa16)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :rabbit :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "asus386/ASUS_ISA-386C_BIOS.bin"))))

(defpc "asus386siq" "[SiS 460] ASUS ISA-386SIQ"
  :type :386dx :cpu (:386dx)
  :clock (33333333 40000000)
  :chipset :sis-460 :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :sis-85c460 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "asus386siq/bios-657e297a703d5076313977.bin"))))

(defpc "ibmps2_m70_type1" "[MCA] IBM PS/2 model 70 (type 1)"
  :type :386dx :cpu (:386dx :486bl)
  :clock (16000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (1024 65536 1024) :nvram 64
  :flags (:video :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m70_type1/15F8302.BIN" "ibmps2_m70_type1/15F8303.BIN"))))

(defpc "ibmps2_m70_type2" "[MCA] IBM PS/2 model 70 (type 2)"
  :type :386dx :cpu (:386dx :486bl)
  :clock (20000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (1024 65536 1024) :nvram 64
  :flags (:video :esdi)
  :kbc (:kbc-at :kbc-ven-ibm :kbc-flag-is-type2) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:linear #xE0000 #x20000 "ibmps2_m70_type2/64F3513.BIN"))))

(defpc "ibmps2_m80_type1" "[MCA] IBM PS/2 model 80 (type 1)"
  :type :386dx :cpu (:386dx :486bl)
  :clock (16000000 0)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (1024 4096 1024) :nvram 64
  :flags (:video)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb :ps1vga-mca)
  :bios ((nil nil (:quad #xE0000 #x20000 "ibmps2_m80/72X7550.BIN" "ibmps2_m80/72X7553.BIN" "ibmps2_m80/72X7556.BIN" "ibmps2_m80/72X7559.BIN"))))

(defpc "ibmps2_m80" "[MCA] IBM PS/2 model 80 (type 2)"
  :type :386dx :cpu (:386dx :486bl)
  :clock (20000000 0)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (1024 65536 1024) :nvram 64
  :flags (:video)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m80/15f6637.bin" "ibmps2_m80/15f6639.bin"))))

(defpc "ibmps2_p70_type1" "[MCA] IBM PS/2 model P70 (type 1)"
  :type :386dx :cpu (:386dx)
  :clock (16000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (1024 8192 1024) :nvram 64
  :flags (:video :video-ext :video-only :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :video :ibm-plasma-vga
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x3) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_p70/38F5957.BIN" "ibmps2_p70/38F5958.BIN"))))

(defpc "ibmps2_p70_type2" "[MCA] IBM PS/2 model P70 (type 2)"
  :type :386dx :cpu (:386dx)
  :clock (16000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (1024 8192 1024) :nvram 64
  :flags (:video :video-ext :video-only :esdi)
  :kbc (:kbc-at :kbc-ven-ibm :kbc-flag-is-type2) :kbc-p1 #xCF0
  :video :ibm-plasma-vga
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x3) :ps1vga-mca)
  :bios ((nil nil (:linear #xE0000 #x20000 "ibmps2_p70/56F7439.BIN"))))

(defpc "ibmps55_m40t" "[MCA] IBM PS/55 model 5540-T"
  :type :386dx :cpu (:386dx :486bl)
  :clock (20000000 0)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (2048 65536 2048) :nvram 64
  :flags (:video :esdi :japanese)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :video :ps55db2
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x4))
  :bios ((nil nil (:linear #xE0000 #x20000 "ibmps55_m40t/95F4451.BIN"))))

(defpc "ibmps55_m50t" "[MCA] IBM PS/55 model 5550-S/T Stage II"
  :type :386dx :cpu (:386dx :486bl)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (2048 65536 2048) :nvram 64
  :flags (:video :esdi :japanese)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x5) :ps1vga-mca)
  :bios ((nil nil (:linear #xE0000 #x20000 "ibmps55_m50t/38F6933.BIN"))))

(defpc "exp4349" "[ALi M1429G] DataExpert EXP4349"
  :type :386dx-486 :cpu (:386dx :socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1429g :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1429g :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "exp4349/biosdump.bin"))))

(defpc "c747" "[OPTi 495SX] CAF Technology C747"
  :type :386dx-486 :cpu (:386dx :socket1)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :opti-495sx :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-siemens) :kbc-p1 #x4F0
  :devices (:nvr-at :opti495sx (:um866x :um82c862f :um866x-ide-pri))
  :bios ((nil nil (:linear #xF0000 #x10000 "c747/486-C747 Tandon.BIN"))))

(defpc "ami495" "[OPTi 495SX] DataExpert OPTI-495SX"
  :type :386dx-486 :cpu (:386dx :socket1)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :opti-495sx :bus (:isa :isa16 :vlb)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4D00) :kbc-p1 #x4F0
  :devices (:nvr-at :opti495sx :fdc-at)
  :bios (("ami495" "AMIBIOS 060692" (:linear #xF0000 #x10000 "ami495/opt495sx.ami"))
         ("mr495" "MR BIOS V1.60" (:linear #xF0000 #x10000 "ami495/opt495sx.mr"))))

(defpc "pred1plus" "[Symphony SL82C460] APC Predator I Plus"
  :type :386dx-486 :cpu (:386dx :socket1)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :symphony-sl82c460 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :sl82c461 :ide-isa (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xF0000 #x10000 "pred1plus/PRED1PLUS.BIN")))
  :aliases ("APC FP-PR1PW-01"))

(defpc "fic4386vcv" "[VIA VT82C495] FIC 4386-VC-V"
  :type :386dx-486 :cpu (:386dx :socket1)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :via-vt82c495 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:nvr-at :via-vt82c49x :fdc-at)
  :bios (("fic4386vcv" "AwardBIOS v4.20 - Revision 1.15K" (:linear #xF0000 #x10000 "fic4386vcv/FIC4386VCV.BIN"))
         ("fic4386vcv_ami" "AMIBIOS 021293 - Revision 1.02" (:linear #xF0000 #x10000 "fic4386vcv/486-4386-VC.BIN"))))

(defpc "ibmps2_m70_type3" "[MCA] IBM PS/2 model 70 (type 3)"
  :type :386dx-486 :cpu (:386dx :486bl :socket1)
  :clock (25000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (2048 65536 2048) :nvram 64
  :flags (:video :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m70_type3/70-a_even.bin" "ibmps2_m70_type3/70-a_odd.bin"))))

(defpc "ibmps2_m80_type3" "[MCA] IBM PS/2 model 80 (type 3)"
  :type :386dx-486 :cpu (:386dx :486bl :socket1)
  :clock (25000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (4096 65536 4096) :nvram 64
  :flags (:video)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m80/64f4356.bin" "ibmps2_m80/64f4355.bin")))
  :aliases ("IBM PS/55 model 5570-V0/V1"))

(defpc "ibmps55_m50v" "[MCA] IBM PS/55 model 5550-V0/V1"
  :type :386dx-486 :cpu (:386dx :486bl :socket1)
  :clock (25000000 0) :millivolts (5000 5000)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (4096 65536 4096) :nvram 64
  :flags (:video :esdi :japanese)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x5) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps55_m50v/56F7416.BIN" "ibmps55_m50v/56F7417.BIN"))))

(defpc "cs4031" "[CS4031] AMI 486 CS4031"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :ct-cs4031 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :cs4031 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "cs4031/CHIPS_1.AMI"))))

(defpc "ga486l" "[OPTi 481] Gigabyte GA-486L"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 25000000) :millivolts (5000 5000)
  :chipset :opti-481 :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti481 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "ga486l/ga-486l_bios.bin"))))

(defpc "vantage4865c" "[OPTi 481] Pioneer Vantage 4865C-25/33"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :opti-481 :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti481 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "vantage4865c/nmc27c512-69cc9b5ad7639879340132.bin"))))

(defpc "precisionv486" "[OPTi 493] Dell Precision V486/xx"
  :type :socket1 :cpu (:socket1)
  :clock (20000000 33333333) :millivolts (5000 5000)
  :chipset :opti-493 :bus (:isa :isa16)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti493 :fdc-at)
  :bios (("precisionv486" "AMIBIOS 070791 (stock)" (:linear #xF0000 #x10000 "precisionv486/dell-486sx.bin"))
         ("precisionv486_modded" "AMIBIOS 070791 (modded, all setup options unhidden)" (:linear #xF0000 #x10000 "precisionv486/dellmod.rom"))))

(defpc "cpc2000le" "[OPTi 493] Leading Edge CPC-2000"
  :type :socket1 :cpu (:socket1)
  :clock (20000000 33333333) :millivolts (5000 5000)
  :chipset :opti-493 :bus (:isa :isa16)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x4F0
  :devices (:nvr-at :opti493 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "cpc2000le/cpc-2000le.bin")))
  :aliases ("Daewoo CPC-2000" "Leading Edge CPC-2004" "Leading Edge CPC-2008"))

(defpc "svc486wb" "[OPTi 493] Silicon Valley Computer 486WB"
  :type :socket1 :cpu (:socket1)
  :clock (33333333 50000000) :millivolts (5000 5000) :multiplier (0 2.0)
  :chipset :opti-493 :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti493 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "svc486wb/svc486wb-AM27C512DIP28.BIN")))
  :aliases ("Golden Star Technology 486WB"))

(defpc "pb400" "[OPTi 495SX] Packard Bell PB400"
  :type :socket1 :cpu (:socket1)
  :clock (16000000 33333333) :millivolts (5000 5000)
  :chipset :opti-495sx :bus (:isa :isa16 :ps2-ports)
  :ram (4096 20480 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x4F0
  :video :oti077-pb400
  :devices (:nvr-at :opti495sx :phoenix-486-jumper-pb400 (:um866x :um82c862f :um866x-ide-pri))
  :bios ((nil nil (:linear #xE0000 #x20000 "pb400/PB_400_SYSTEM_VGA_BIOS.BIN")))
  :aliases ("Packard Bell PB401T"))

(defpc "mvi486" "[OPTi 498] Mylex MVI486"
  :type :socket1 :cpu (:socket1)
  :clock (20000000 33333333) :millivolts (5000 5000)
  :chipset :opti-498 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x4F0
  :devices (:nvr-at :opti498 :ide-isa (:pc873xx :pcx73xx-ide-pri :pcx730x-398))
  :bios ((nil nil (:linear #xF0000 #x10000 "mvi486/MVI627.BIN"))))

(defpc "isa486" "[SiS 401] ASUS ISA-486"
  :type :socket1 :cpu (:socket1)
  :clock (16000000 50000000) :millivolts (5000 5000)
  :chipset :sis-401 :bus (:isa :isa16)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :sis-85c401 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "isa486/ISA-486.BIN"))))

(defpc "sis401" "[SiS 401] Chaintech 4xxSX/SC"
  :type :socket1 :cpu (:socket1)
  :clock (16000000 50000000) :millivolts (5000 5000)
  :chipset :sis-401 :bus (:isa :isa16)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :sis-85c401 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "sis401/SIS401-2.AMI"))))

(defpc "av4" "[SiS 460] ABIT AB-AV4"
  :type :socket1 :cpu (:socket1)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :sis-460 :bus (:isa :isa16 :vlb)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :sis-85c460 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "av4/amibios_486dx_isa_bios_aa4025963.bin"))))

(defpc "decpclpv" "[SiS 461] DEC DECpc LPV+"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 50000000) :millivolts (5000 5000)
  :chipset :sis-461 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 65536 1024) :nvram 128
  :flags (:video :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :s3-86c805-onboard-vlb
  :devices (:nvr-at :sis-85c461 :ide-isa-2ch (:fdc37c6xx :fdc37c663 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xE0000 #x20000 "decpclpv/bios.bin"))))

(defpc "advantage40xxd" "[SiS 471] AST Advantage! 40xxd"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000) :multiplier (0 2)
  :chipset :sis-471 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (4096 36864 4096) :nvram 128
  :flags (:video :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :gd5424-onboard
  :devices (:nvr-at :sis-85c471 (:um866x :um82c863f :um866x-ide-pri) :intel-flash-bxt)
  :bios ((nil nil (:linear #xE0000 #x20000 "advantage40xxd/AST101.09A"))))

(defpc "dtk461" "[Symphony SL82C460] DTK PKM-0031Y"
  :type :socket1 :cpu (:socket1)
  :clock (16000000 50000000) :millivolts (5000 5000)
  :chipset :symphony-sl82c460 :bus (:isa :isa16)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :sl82c461 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "dtk461/DTK.BIO"))))

(defpc "486vchd" "[VIA VT82C495] FIC 486-VC-HD"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 50000000) :millivolts (5000 5000)
  :chipset :via-vt82c495 :bus (:isa :isa16)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :via-vt82c49x :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "486vchd/486-4386-VC-HD.BIN"))))

(defpc "vect486vl" "[VLSI 82C480] HP Vectra 486VL"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :vlsi-vl82c480 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 32768 2048) :nvram 128
  :flags (:video :ide-pri)
  :kbc-p1 #xCF0
  :video :gd5426-onboard-isa
  :devices (:vl82c480 :vl82c113 :ide-isa (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xC0000 #x40000 "vect486vl/aa0500.ami"))))

(defpc "d824" "[VLSI 82C481] Siemens-Nixdorf D824"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :vlsi-vl82c481 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 32768 2048) :nvram 256
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :video :gd5428-onboard
  :devices (:vl82c480 :vl82c113 :ide-isa (:fdc37c6xx :fdc37c651))
  :bios ((nil nil (:linear #xC0000 #x40000 "d824/fts-biosupdated824noflashbiosepromv320-320334-160.bin"))))

(defpc "pcs44c" "[VLSI 82C486] Olivetti PCS 44/C"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 25000000) :millivolts (5000 5000)
  :chipset :vlsi-vl82c486 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 20480 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc-p1 #xCF0
  :video :oti077-pcs44c
  :devices (:vl82c486 :tulip-jumper :vl82c113 :ide-isa (:pc873xx :pcx73xx-ide-pri :pcx730x-398) :intel-flash-bxt)
  :bios ((nil nil (:linear #xE0000 #x20000 "pcs44c/V032004G.25"))))

(defpc "sensation1" "[VLSI 82C486] Tandy Sensation! (25-1650)"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 25000000) :millivolts (5000 5000)
  :chipset :vlsi-vl82c486 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 32768 2048) :nvram 128
  :flags (:video :gameport :sound :ide-pri)
  :kbc-p1 #x4F0
  :video :paradise-wd90c31-onboard
  :sound :sensationaud
  :devices (:ide-isa :vl82c486 :vl82c113 :pssj-1e0 :fdc-at-nsc-dp8473)
  :bios ((nil nil (:linear #xE0000 #x20000 "sensation1/P1033PCD_01.10.01_11-11-92_E687_Sensation_1_BIOS.bin"))))

(defpc "tuliptc38" "[VLSI 82C486] Tulip 486 DC/DT"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :vlsi-vl82c486 :bus (:isa :isa16)
  :ram (2048 32768 2048) :nvram 128
  :flags (:video :apm :ide-pri)
  :kbc-p1 #x4F0
  :video :gd5426-onboard
  :devices (:vl82c486 :tulip-jumper :vl82c113 :ide-isa (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xF0000 #x40000 "tuliptc38/TULIP1.BIN") (:aux-linear #xC0000 #x8000 "tuliptc38/VBIOS.BIN")))
  :aliases ("Tulip TC38"))

(defpc "asus48625" "[ZyMOS Poach] ASUS 486/25"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 25000000) :millivolts (5000 5000)
  :chipset :zymos-poach :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-award #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :asus48625 :port-92-key :fdc-at)
  :bios ((nil nil (:interleaved #xF0000 #x10000 "asus48625/Mainboard_Asus_486-25_Rev211_LOW_EVEN_AM27C256-DIP28.bin" "asus48625/Mainboard_Asus_486-25_Rev211_HIGH_ODD_AM27C256-DIP28.bin"))))

(defpc "isa486c" "[ZyMOS Poach] ASUS ISA-486C"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :zymos-poach :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-award #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :isa486c :port-92-key :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "isa486c/asus-isa-486c-401a0-040591-657e2c17a0218417632602.bin"))))

(defpc "genoa486" "[ZyMOS Poach] Genoa Unknown 486"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :zymos-poach :bus (:isa :isa16)
  :ram (1024 16384 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :compaq-genoa :port-92-key :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "genoa486/AMI486.BIO"))))

(defpc "ibmps2_m70_type4" "[MCA] IBM PS/2 model 70 (type 4)"
  :type :socket1 :cpu (:socket1)
  :clock (25000000 0) :millivolts (5000 5000) :not-cpu (:cpu-i486sx :cpu-i486sx-slenh :cpu-am486sx :cpu-cx486s)
  :chipset :proprietary :bus (:mca :mca32 :ps2-ports)
  :ram (2048 65536 2048) :nvram 64
  :flags (:softfloat-only :video :esdi)
  :kbc (:kbc-at :kbc-ven-ibm) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-ps2-mca :ns16550 :lpt-port :port-6x-ps2 :port-92 :ps2-nvr-8kb (:esdi-integrated #x4) :ps1vga-mca)
  :bios ((nil nil (:interleaved #xE0000 #x20000 "ibmps2_m70_type4/64F3126.BIN" "ibmps2_m70_type4/64F3125.BIN"))))

(defpc "pb410a" "[ACC 2168] Packard Bell PB410A"
  :type :socket2 :cpu (:socket3)
  :clock (20000000 33333333) :millivolts (5000 5000)
  :chipset :acc-2168 :bus (:isa :isa16 :ps2-ports)
  :ram (4096 36864 1024) :nvram 128
  :flags (:video :gameport :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :ht216-32-pb410a
  :devices (:nvr-at :ide-isa :acc3221 :acc2168 :phoenix-486-jumper)
  :bios (("pb410a" "PhoenixBIOS A486 - Revision 1.01.E" (:linear #xE0000 #x20000 "pb410a/pb410a.080337.4abf.u25.bin"))
         ("pb410a_p4hs10" "PhoenixBIOS 4.05 - Revision P4HS10 (by Micro Firmware)" (:linear #xE0000 #x20000 "pb410a/p4hs10.bin")))
  :aliases ("Packard Bell PB410" "Packard Bell PB420" "Packard Bell PB420T"))

(defpc "ali1429" "[ALi M1429] Olystar LIL1429"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (5000 5000)
  :chipset :ali-m1429 :bus (:isa :isa16 :vlb)
  :ram (1024 32768 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1429 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "ali1429/ami486.BIN"))))

(defpc "acera1g" "[ALi M1429G] Acer A1G"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :ali-m1429g :bus (:isa :isa16 :ps2-ports)
  :ram (4096 36864 1024) :nvram 128
  :flags (:video :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-acer) :kbc-p1 #x4008F0
  :video :gd5428-onboard
  :ide :ide-ali5213
  :devices (:nvr-at :ali1429g (:pc87310 :pc87310-ali))
  :bios ((nil nil (:linear #xE0000 #x20000 "acera1g/4alo001.bin"))))

(defpc "win486" "[ALi M1429G] Kaimei SA-486 VL-BUS M.B."
  :type :socket2 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1429g :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:ps2-kbc :apm)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1429g :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "win486/ali1429g.amw"))))

(defpc "pci400ca" "[i420TX] J-Bond PCI400C-A"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (5000 5000)
  :chipset :intel-420tx :bus (:isa :isa16 :pci)
  :ram (1024 65536 1024) :nvram 128
  :flags (:scsi)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :scsi :ncr53c810-onboard-pci
  :devices (:nvr-at :sio :intel-flash-bxt-ami :i420tx :fdc-at)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x01 :scsi 1 2 3 4) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "pci400ca/486-AA008851.BIN"))))

(defpc "g486ip" "[IMS 8848] Tekram G486IP"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :ims-8848 :bus (:isa :isa16 :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x5000) :kbc-p1 #x4F0
  :devices (:nvr-at :ims8848 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :normal 3 4 1 2) (#x0E :normal 2 3 4 1) (#x0D :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "g486ip/G486IP.BIN"))))

(defpc "cougar" "[OPTi 499] Alaris COUGAR 486BL"
  :type :socket2 :cpu (:socket3 :486bl)
  :clock (25000000 50000000) :millivolts (5000 5000)
  :chipset :opti-499 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-vlb :opti499 (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xF0000 #x10000 "cougar/COUGRMRB.BIN"))))

(defpc "s1437" "[SiS 411] Tyan 486VL/EISA (S1437)"
  :type :socket2 :cpu (:socket3)
  :clock (16000000 50000000) :millivolts (5000 5000)
  :chipset :sis-411 :bus (:isa :isa16 :eisa :vlb)
  :ram (1024 262144 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :sis-85c411 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "s1437/tyan_vl_eisa_v20.bin"))))

(defpc "spc7500p" "[SiS 460] Samsung SPC-7500P"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :sis-460 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 65536 1024) :nvram 128
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x20300) :kbc-p1 #xCF0
  :devices (:nvr-at :sis-85c460 :ide-vlb (:pc87310 :pcx73xx-ide))
  :bios ((nil nil (:linear #xE0000 #x20000 "spc7500p/7500NOSC.BIN"))))

(defpc "auvacam" "[SiS 461] Auva Computer CAM/SG0"
  :type :socket2 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :sis-461 :bus (:isa :isa16 :vlb)
  :ram (1024 32768 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-phoenix #x20300) :kbc-p1 #xCF0
  :devices (:nvr-at :sis-85c461 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "auvacam/CAM33-40-50-SG0.rom")))
  :aliases ("Auva Computer CPM/xx-SG0"))

(defpc "dell466np" "[SiS 461] Dell System 4xx/NP"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :sis-461 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 32768 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x2420
  :video :gd5428-onboard-vlb
  :devices (:nvr-at :sis-85c461 :ide-isa (:fdc37c6xx :fdc37c661 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xC0000 #x40000 "dell466np/466np.bin"))))

(defpc "valuepoint433" "[SiS 461] IBM PS/ValuePoint 433DX/Si"
  :type :socket2 :cpu (:socket3)
  :clock (33333333 33333333) :millivolts (5000 5000)
  :chipset :sis-461 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 65536 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :video :et4000w32-onboard
  :devices (:nvr-at :ide-isa :sis-85c461 (:fdc37c6xx :fdc37c661 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xC0000 #x40000 "valuepoint433/$IMAGEP.FLH"))))

(defpc "ibmps1_2133" "[VLSI 82C480] IBM PS/1 model 2133"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :vlsi-vl82c480 :bus (:isa :isa16 :ps2-ports)
  :ram (1024 65536 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc-p1 #x4F0
  :video :gd5428-onboard
  :devices ((:vl82c480 :cache-size) :vl82c113 :ide-isa (:pc873xx :pcx73xx-ide-pri :pcx73xx-fdc-on :pcx73xx-densel-low :pcx730x-398))
  :bios (("ps1_2133_65g9499" "IBM PS/1 BIOS - Revision 65G9499 (09/01/93)" (:linear #xE0000 #x20000 "ibmps1_2133/65g9499.bin"))
         ("ps1_2133_52g2973" "IBM PS/1 BIOS - Revision 52G2973 (01/22/93)" (:linear #xE0000 #x20000 "ibmps1_2133/ps1_2133_52g2974_rom.bin"))))

(defpc "monsoon" "[VLSI 82C480] Intel Classic R"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :vlsi-vl82c480 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 32768 2048) :nvram 128
  :flags (:video :ide-pri)
  :kbc-p1 #xCE0
  :video :gd5428-onboard-vlb
  :devices (:vl82c480 :vl82c113 :ide-vlb (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri) :intel-flash-bxt-ami :phoenix-486-jumper-monsoon)
  :bios ((nil nil (:intel-inverted #x20000 "monsoon/1009AC0_.BIO")))
  :aliases ("Intel Classic R Plus" "Intel Monsoon"))

(defpc "martin" "[VLSI 82C480] ZEOS Martin"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :vlsi-vl82c480 :bus (:isa :isa16 :vlb)
  :ram (2048 65536 2048) :nvram 128
  :flags (:ide-pri)
  :kbc-p1 #x4F0
  :devices (:vl82c480 :vl82c113 :ide-vlb (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri) :intel-flash-bxt)
  :bios ((nil nil (:linear #xE0000 #x20000 "martin/NONSCSI.ROM"))))

(defpc "sensation2" "[VLSI 82C486] Tandy Sensation! II (25-1651)"
  :type :socket2 :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :vlsi-vl82c486 :bus (:isa :isa16 :ps2-ports)
  :ram (2048 65536 2048) :nvram 128
  :flags (:video :ide-pri)
  :kbc-p1 #x4F0
  :video :gd5428-vlb-onboard-tandy
  :devices (:ide-isa :vl82c486 :vl82c113 (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri :ct721))
  :bios ((nil nil (:linear #xE0000 #x20000 "sensation2/TANDY_SENSATION_2_011004_10051993.BIN"))))

(defpc "pb430" "[ACC 2168] Packard Bell PB430"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 33333333) :millivolts (3300 5000)
  :chipset :acc-2168 :bus (:isa :isa16 :ps2-ports)
  :ram (4096 65536 1024) :nvram 128
  :flags (:video :gameport :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :gd5424-onboard
  :devices (:nvr-at :ide-isa :acc3221 :acc2168 :phoenix-486-jumper-pb430)
  :bios ((nil nil (:linear #xE0000 #x20000 "pb430/PB430-Dump-2.bin")))
  :aliases ("Packard Bell PB440" "Packard Bell PB440T"))

(defpc "atc1762" "[ALi M1429G] A-Trend ATC-1762"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1429g :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami :kbc-flag-is-clone :kbc-flag-is-asic #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1429g :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "atc1762/atc1762.bin"))))

(defpc "ecsal486" "[ALi M1429G] ECS AL486"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000) :not-cpu (:cpu-cx486s :cpu-cx486dx :cpu-cx5x86)
  :chipset :ali-m1429g :bus (:isa :isa16 :vlb)
  :ram (1024 98304 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1429g :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "ecsal486/ECS_AL486.BIN"))))

(defpc "ap4100aa" "[ALi M1429G] Lanner Electronics AP-4100AA"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1429g :bus (:isa :isa16)
  :ram (1024 131072 1024) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1429g :ide-vlb (:um866x :um8663bf))
  :bios ((nil nil (:linear #xF0000 #x10000 "ap4100aa/M27C512DIP28.BIN"))))

(defpc "4gpv5" "[Contaq 82C596A] A-Trend 4GPV5"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :contaq-82c596 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :contaq-82c596a)
  :bios ((nil nil (:linear #xF0000 #x10000 "4gpv5/4GPV5.bin"))))

(defpc "greenb" "[Contaq 82C597] Visionex Green-B"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :contaq-82c597 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x5000) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :contaq-82c597)
  :bios ((nil nil (:linear #xF0000 #x10000 "greenb/4gpv31-ami-1993-8273517.bin")))
  :aliases ("A-Trend 4GPV3"))

(defpc "xenon" "[OPTi 499] ADD-X Normerel Xenon"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :opti-499 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:nvr-at :opti499 :ide-vlb (:fdc37c6xx :fdc37c661 :fdc37c6xx-ide-pri) :intel-flash-bxt)
  :bios ((nil nil (:linear #xE0000 #x20000 "xenon/addx-bios-7-71-i28f001.bin"))))

(defpc "cobalt" "[OPTi 499] Alaris Cobalt LPX"
  :type :socket3 :cpu (:socket3 :486bl)
  :clock (25000000 50000000) :millivolts (5000 5000) :not-cpu (:cpu-p24t)
  :chipset :opti-499 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:video :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :video :gd5428-vlb-onboard
  :ide :ide-opti611-vlb
  :devices (:nvr-at :opti499 :ide-isa-sec (:fdc37c6xx :fdc37c665))
  :bios ((nil nil (:linear #xE0000 #x20000 "cobalt/Cobalt_2.3.BIN"))))

(defpc "403tg" "[OPTi 895] Jetway J-403TG"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (3300 5000)
  :chipset :opti-895-802g :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices ((:nvr-at :nvr-hack ?  nvr-ami-1994  :  nvr-at) :opti895 :fdc-at)
  :bios (("403tg" "AMI WinBIOS (121593)" (:linear #xF0000 #x10000 "403tg/J403TGRevD.BIN"))
         ("403tg_award" "AwardBIOS v4.50G" (:linear #xF0000 #x10000 "403tg/403TG.BIN"))
         ("403tg_mr" "MR BIOS V2.02" (:linear #xF0000 #x10000 "403tg/MRBiosOPT895.bin"))))

(defpc "acerv10" "[SiS 461] Acer V10"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (5000 5000)
  :chipset :sis-461 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-acer) :kbc-p1 #x4008F0
  :devices (:nvr-at :sis-85c461 :ide-isa :fdc-at)
  :bios ((nil nil (:linear #xE0000 #x20000 "acerv10/ALL.BIN"))))

(defpc "win471" "[SiS 471] ABIT AB-AH4"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 40000000) :millivolts (5000 5000) :not-cpu (:cpu-cx5x86)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sis-85c471)
  :bios ((nil nil (:linear #xF0000 #x10000 "win471/486-SiS_AC0360136.BIN"))))

(defpc "win471t" "[SiS 471] ABIT AB-AH4T"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 40000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami :kbc-flag-is-clone :kbc-flag-is-asic #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-at (:sis-85c471 :sis-params))
  :bios ((nil nil (:linear #xF0000 #x10000 "win471t/486-SiS_AB6680759.BIN"))))

(defpc "vi15g" "[SiS 471] Acer Vi15G"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sis-85c471)
  :bios ((nil nil (:linear #xF0000 #x10000 "vi15g/vi15gr23.rom")))
  :aliases ("AOpen Vi15G"))

(defpc "vli486sv2g" "[SiS 471] ASUS VL/I-486SV2GX4"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sis-85c471)
  :bios ((nil nil (:linear #xF0000 #x10000 "vli486sv2g/0402.001"))))

(defpc "dvent4xx" "[SiS 471] DEC Venturis 4xx"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :ps2-ports)
  :ram (4096 69632 4096) :nvram 128
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #xCF0
  :video :s3-trio32-onboard-vlb
  :ide :ide-cmd640-vlb-pri
  :devices (:nvr-at :sis-85c471 (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec))
  :bios ((nil nil (:linear #xE0000 #x20000 "dvent4xx/Venturis466_BIOS.BIN"))))

(defpc "dtk486" "[SiS 471] DTK PKM-0038S E-2"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000) :not-cpu (:cpu-cx486s :cpu-cx486dx :cpu-cx5x86)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami :kbc-flag-is-clone :kbc-flag-is-asic #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sis-85c471)
  :bios ((nil nil (:linear #xF0000 #x10000 "dtk486/4siw005.bin"))))

(defpc "ami471" "[SiS 471] Epox GXA486SG"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami :kbc-flag-is-clone :kbc-flag-is-asic #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sis-85c471)
  :bios ((nil nil (:linear #xF0000 #x10000 "ami471/SIS471BE.AMI"))))

(defpc "lpm30" "[SiS 471] Micronics LPM30"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :sound :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :mach64gx-vlb-onboard
  :sound :ess-688
  :ide :ide-cmd640-vlb-pri
  :devices (:nvr-at :sis-85c471 (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "lpm30/n28f001bx-t-at-plcc32-miconics-lpm30.bin")))
  :aliases ("Micronics 09-00232-xx"))

(defpc "tg486g" "[SiS 471] TriGem Olympia-K"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (1024 65536 1024) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami-trigem #x5A00) :kbc-p1 #xCF0
  :video :paradise-wd90c33-onboard
  :devices (:nvr-at :sis-85c471 :ide-isa (:fdc37c6xx :fdc37c651 :fdc37c6xx-ide-pri))
  :bios ((nil nil (:linear #xC0000 #x40000 "tg486g/tg486g.bin")))
  :aliases ("TriGem TG486G" "TriGem TG486GM"))

(defpc "px471" "[SiS 471] Unknown VL-BUS 471 REV. A1"
  :type :socket3 :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sis-85c471 :ide-vlb)
  :bios ((nil nil (:linear #xF0000 #x10000 "px471/SIS471A1.PHO"))))

(defpc "vs486f3vl" "[Symphony SL82C460] Y.M.S. VEGA VS486F-3VL"
  :type :socket3 :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (5000 5000)
  :chipset :sis-471 :bus (:isa :isa16 :vlb)
  :ram (1024 65536 1024) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :sl82c461 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "vs486f3vl/vega-vs486f-3vl-060692.bin")))
  :aliases ("VEGA MB-SYP243LV-V12"))

(defpc "ms4134" "[ALi M1429G] MSI MS-4134"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (5000 5000)
  :chipset :ali-m1429g :bus (:isa :isa16 :vlb :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ide-isa :ali1429g (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :ali1435 :sst-flash-29ee010)
  :pci-config :flag-mechanism-1flag-mechanism-2always-expose-dev0
  :pci-slots ((#x00 :northbridge) (#x0B :scsi 4 1 2 3) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x10 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "ms4134/4alm001.bin"))))

(defpc "tg486gp" "[ALi M1429G] TriGem Talent"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1429g :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami-trigem #x5A00) :kbc-p1 #x4F0
  :devices (:nvr-at :ide-isa :ali1429g (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :ali1435 :sst-flash-29ee010)
  :pci-config :flag-mechanism-1flag-mechanism-2always-expose-dev0
  :pci-slots ((#x00 :northbridge) (#x0F :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x10 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "tg486gp/tg486gp.bin")))
  :aliases ("TriGem TG486GP" "TriGem TG486HQ"))

(defpc "sbc490" "[ALi M1489] AAEON SBC-490"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1489 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :video :tgui9440-onboard-pci
  :devices (:nvr-at :ali1489 (:fdc37c6xx :fdc37c665) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :normal 2 3 4 1) (#x0E :normal 3 4 1 2) (#x0D :normal 4 1 2 3) (#x0C :normal 1 2 3 4) (#x01 :video 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "sbc490/07159589.rom"))))

(defpc "abpb4" "[ALi M1489] ABIT AB-PB4"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1489 :bus (:isa :isa16 :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ali #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1489 (:w837x7 :w83787f :w837x7-key-89) :sst-flash-29ee010)
  :pci-config :can-switch-type
  :pci-slots ((#x00 :northbridge) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "abpb4/486-AB-PB4.BIN"))))

(defpc "arb1476" "[ALi M1489] Acrosser AR-B1476"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1489 :bus (:isa :isa16 :ps2-ports)
  :ram (8192 73728 1024) :nvram 256
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x14000) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1489 (:fdc37c669 #x0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "arb1476/w1476b.v21"))))

(defpc "tf486" "[ALi M1489] ESA TF-486"
  :type :socket3-pci :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1489 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x14000) :kbc-p1 #xCF0
  :devices (:nvr-at :ali1489 (:w83977 :w83977ef :w83977-no-nvr) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0C :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "tf486/tf486v10.BIN"))))

(defpc "win486pci" "[ALi M1489] Kentech Computer PCI486 V1-HJ3"
  :type :socket3-pci :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1489 :bus (:isa :isa16 :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #x4F0
  :devices (:nvr-at :ali1489 (:gm82c803ab :gm82c803b))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "win486pci/v1hj3.BIN"))))

(defpc "ms4145" "[ALi M1489] MSI MS-4145"
  :type :socket3-pci :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :ali-m1489 :bus (:isa :isa16 :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:ps2-kbc :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ali #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :ali1489 (:w837x7 :w83787f :w837x7-key-88) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "ms4145/AG56S.ROM"))))

(defpc "486pi" "[i420EX] AIR 486PI"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000) :not-cpu (:cpu-enh-am486dx :cpu-cx486s :cpu-cx486dx :cpu-cx5x86)
  :chipset :intel-420ex :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at (:fdc37c6xx :fdc37c665) :i420ex-ide)
  :pci-config :type-1
  :pci-slots ((#x05 :northbridge) (#x12 :normal 1 2 1 2) (#x13 :normal 2 1 2 1) (#x14 :normal 1 2 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "486pi/486pi.bin")))
  :aliases ("Advanced Integration Research 486PI"))

(defpc "bat4ip3e" "[i420EX] Anigma BAT4IP3e"
  :type :socket3-pci :cpu (:socket3)
  :clock (33333333 33333333) :millivolts (3300 5000)
  :chipset :intel-420ex :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci-single-channel
  :devices (:nvr-at :phoenix-486-jumper-pci :i420ex (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec))
  :pci-config :type-1
  :pci-slots ((#x05 :northbridge) (#x0B :ide #xFE #xFF 0 0) (#x08 :normal 1 2 1 2) (#x09 :normal 2 1 2 1) (#x0A :normal 1 2 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "bat4ip3e/404C.ROM"))))

(defpc "486ap4" "[i420EX] ASUS PVI-486AP4"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (3300 5000)
  :chipset :intel-420ex :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-at :i420ex-ide)
  :pci-config :type-1
  :pci-slots ((#x05 :northbridge) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "486ap4/0205.002"))))

(defpc "sb486p" "[i420EX] ICS SB486P"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :intel-420ex :bus (:isa :isa16 :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x5200) :kbc-p1 #xCF0
  :devices (:nvr-at (:i82091aa :i82091aa-26e) :i420ex-ide)
  :pci-config :type-1
  :pci-slots ((#x05 :northbridge) (#x14 :normal 1 2 1 2) (#x13 :normal 2 1 2 1))
  :bios ((nil nil (:linear #xE0000 #x20000 "sb486p/amiboot.rom"))))

(defpc "ninja" "[i420EX] Intel Classic/PCI ED"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :intel-420ex :bus (:isa :isa16 :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:ps2-kbc :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :devices (:nvr-at :intel-flash-bxt-ami :i420ex-ide (:i82091aa :i82091aa-022))
  :pci-config :type-1
  :pci-slots ((#x05 :northbridge) (#x11 :normal 1 2 1 2) (#x13 :normal 2 1 2 1) (#x0B :normal 2 1 2 1))
  :bios ((nil nil (:intel-inverted #x20000 "ninja/1008AY0_.BIO")))
  :aliases ("Intel Ninja" "Intel Classic/PCI Expandable Desktop"))

(defpc "amis76" "[i420TX] AMI Super Voyager PCI"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :intel-420tx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :sio (:fdc37c6xx :fdc37c665) :intel-flash-bxt-ami :i420tx :ide-pci)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x0E :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x02 :southbridge))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "s76p/S76P.ROM")))
  :aliases ("AMI S76"))

(defpc "486sp3" "[i420TX] ASUS PCI/I-486SP3"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (5000 5000)
  :chipset :intel-420tx :bus (:isa :isa16 :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:ide-pri :scsi)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :scsi :ncr53c810-onboard-pci
  :devices (:nvr-at :ide-isa :sio (:fdc37c6xx :fdc37c663 :fdc37c6xx-ide-pri) :sst-flash-29ee010 :i420tx)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x01 :scsi 1 2 3 4) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "486sp3/awsi2737.bin"))))

(defpc "alfredo" "[i420TX] Intel Classic/PCI"
  :type :socket3-pci :cpu (:socket3)
  :clock (33333333 33333333) :millivolts (3300 5000)
  :chipset :intel-420tx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCE0
  :devices (:nvr-at :ide-pci :sio (:fdc37c6xx :fdc37c663) :intel-flash-bxt-ami :i420tx)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x01 :ide) (#x06 :normal 3 2 1 4) (#x0E :normal 2 1 3 4) (#x0C :normal 1 3 2 4) (#x02 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "alfredo/1010AQ0_.BIO")))
  :aliases ("Intel Alfredo"))

(defpc "486sp3g" "[i420ZX] ASUS PCI/I-486SP3G"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :intel-420zx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 128
  :flags (:apm :ide-pri :scsi)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :scsi :ncr53c810-onboard-pci
  :devices (:nvr-at :ide-isa :sio-zb (:pc873xx :pc87332 :pcx73xx-ide-pri :pcx730x-398) :sst-flash-29ee010 :i420zx)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x01 :scsi 1 2 3 4) (#x06 :normal 1 2 3 4) (#x05 :normal 2 3 4 1) (#x04 :normal 3 4 1 2) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "486sp3g/PCI-I-486SP3G_0306.001 (Beta).bin"))))

(defpc "sb486pv" "[i420ZX] ICS SB486PV"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :intel-420zx :bus (:isa :isa16 :pci)
  :ram (2048 65536 2048) :nvram 128
  :flags (:video :ps2-kbc :pci-internal :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x5000) :kbc-p1 #xCF0
  :video :gd5436-onboard-pci-ics
  :ide :ide-rz1000-pci-single-channel
  :devices (:nvr-at :sio-zb (:i82091aa :i82091aa-26e) :intel-flash-bxt :i420zx)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x0E :ide) (#x0F :video 1 2 3 4) (#x02 :southbridge))
  :bios (("sb486pv" "AMIBIOS 6 (071595) - Revision 1301" (:linear #xE0000 #x20000 "sb486pv/amiboot.rom"))
         ("sb486pv_0108" "AMI WinBIOS (062594) - Revision 0108" (:linear #xE0000 #x20000 "sb486pv/41-0108-062594-SATURN2.rom"))
         ("sb486pv_0301" "AMI WinBIOS (062594) - Revision 0301" (:linear #xE0000 #x20000 "sb486pv/0301-062594-SATURN2.rom"))))

(defpc "pci400cb" "[IMS 8848] J-Bond PCI400C-B"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :ims-8848 :bus (:isa :isa16 :vlb :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-ami #x5000) :kbc-p1 #xCF0
  :devices (:nvr-at :ims8848 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :normal 4 3 2 1) (#x0E :normal 3 4 1 2) (#x0D :normal 2 3 4 1) (#x0C :normal 1 2 3 4))
  :bios (("pci400cb" "AMI WinBIOS (061594) - Revision 03/21/95" (:linear #xE0000 #x20000 "pci400cb/032295.ROM"))
         ("pci400cb_060692" "AMIBIOS 060692 - Revision 08/03/94" (:linear #xE0000 #x20000 "pci400cb/080394.ROM"))))

(defpc "pc330_6573" "[OPTi 802G] IBM PC 330 (type 6573)"
  :type :socket3-pci :cpu (:socket3-pc330)
  :clock (20000000 50000000) :millivolts (3300 5000) :multiplier (2.0 3.0)
  :chipset :opti-895-802g :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :video :gd5430-onboard-vlb
  :ide :ide-opti611-vlb
  :devices (:ide-vlb-2ch :opti602 :opti802g :opti822 (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x0B :normal 1 2 3 4) (#x0C :normal 5 6 7 8) (#x0D :normal 9 10 11 12) (#x0E :video 13 14 15 16))
  :bios (("pc330_6573" "English" (:linear #xE0000 #x20000 "pc330_6573/$IMAGES.USF"))
         ("aptiva510" "Japanese (Aptiva 510/710/Vision)" (:linear #xE0000 #x20000 "pc330_6573/aptiva510_$IMAGES.USF")))
  :aliases ("Aptiva 510" "Aptiva 710" "Aptiva Vision"))

(defpc "pb450" "[OPTi 895] Packard Bell PB450"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :opti-895-802g :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #xCF0
  :video :gd5428-vlb-onboard-pb450
  :ide :ide-opti611-vlb
  :devices (:ide-vlb-2ch :opti895 :opti602 :opti822 (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :intel-flash-bxt :phoenix-486-jumper-pci)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 5 6 7 8))
  :bios (("pb450a" "PhoenixBIOS 4.03 - Revision PNP 1.1A" (:linear #xE0000 #x20000 "pb450/PNP11A.bin"))
         ("pb450a_p4hs20" "PhoenixBIOS 4.05 - Revision P4HS20 (by Micro Firmware)" (:linear #xE0000 #x20000 "pb450/p4hs20.BIN")))
  :aliases ("Packard Bell Firehawk"))

(defpc "acerp3" "[SiS 496] Acer P3"
  :type :socket3-pci :cpu (:socket3)
  :clock (20000000 33333333) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 262144 1024) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-acer #x4200) :kbc-p1 #x4008F0
  :video :gd5434-onboard-pci
  :ide :ide-cmd640-pci-legacy-only
  :devices (:ide-pci-2ch :sis-85c496 (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x09 :video) (#x0A :ide) (#x12 :normal 3 4 1 2) (#x13 :normal 2 3 4 1) (#x14 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "acerp3/Acer Mate 600 P3 BIOS U13 V2.0R02-J3 ACR8DE00-S00-950911-R02-J3.bin"))))

(defpc "486sp3c" "[SiS 496] ASUS PVI-486SP3"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:ide-pci-2ch :sis-85c496 (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "486sp3c/SI4I0306.AWD"))))

(defpc "ls486e" "[SiS 496] Lucky Star LS-486E"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :pci)
  :ram (2048 229376 1024) :nvram 256
  :flags (:ps2-kbc :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:ide-pci-2ch :sis-85c496-ls486e (:fdc37c6xx :fdc37c665))
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x0B :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x06 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "ls486e/LS486E RevC.BIN"))))

(defpc "m4li" "[SiS 496] Micronics M4Li"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 40000000) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 262144 1024) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:ide-pci-2ch :sis-85c496 (:fdc37c6xx :fdc37c665))
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x0B :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x07 :normal 4 1 2 3) (#x0F :normal 3 4 1 2))
  :bios (("m4li" "PhoenixBIOS 4.04 - Revision M4LI-04sc" (:linear #xE0000 #x20000 "m4li/M4LI.04S"))
         ("m4limc" "PhoenixBIOS 4.04 - Revision M4LI-05PM (Micron OEM)" (:linear #xE0000 #x20000 "m4li/m4li.5pm")))
  :aliases ("Micron MBD001035-xx"))

(defpc "ms4144" "[SiS 496] MSI MS-4144"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :pci)
  :ram (2048 65536 1024) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:ide-pci-2ch :sis-85c496-ls486e (:w837x7 :w83787f :w837x7-key-89) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x03 :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0F :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "ms4144/ms-4144-1.4.bin"))))

(defpc "r418" "[SiS 496] Rise R418"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :pci)
  :ram (1024 262144 1024) :nvram 256
  :flags (:ps2-kbc :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:ide-pci-2ch :sis-85c496 (:fdc37c6xx :fdc37c665))
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x0B :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x07 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "r418/r418i.bin"))))

(defpc "4saw2" "[SiS 496] Soyo 4SAW2"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000) :not-cpu (:cpu-i486sx :cpu-i486dx :cpu-am486sx :cpu-am486dx)
  :chipset :sis-496 :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (2048 262144 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:ide-pci-2ch :sis-85c496 (:w837x7 :w83777f :w837x7-key-89) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x0B :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x11 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "4saw2/4saw0911.bin"))))

(defpc "4dps" "[SiS 496] Zida Tomato 4DPS"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :sis-496 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:gameport :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:ide-pci-2ch :sis-85c496 (:w837x7 :w83787if :w837x7-key-89) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x05 :northbridge) (#x0B :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0E :normal 3 4 1 2) (#x07 :normal 4 1 2 3))
  :bios (("4dps" "AwardBIOS v4.51PG - Revision 1.72F (Funworld OEM)" (:linear #xE0000 #x20000 "4dps/4DPS172G.BIN"))
         ("4dps_0995tjb" "AwardBIOS v4.50G - Revision 09/21/95 (Taken/J-Bond OEM)" (:linear #xE0000 #x20000 "4dps/uni4967.awa"))
         ("4dps_14" "AwardBIOS v4.50G - Revision 1.4" (:linear #xE0000 #x20000 "4dps/4dps14.bin"))
         ("4dps_16" "AwardBIOS v4.50G - Revision 1.6" (:linear #xE0000 #x20000 "4dps/4dps_160.bin"))
         ("4dps_0196tjb" "AwardBIOS v4.50G - Revision 01/10/96 (Taken/J-Bond OEM)" (:linear #xE0000 #x20000 "4dps/uni496-p.bin"))
         ("4dps_401" "AwardBIOS v4.50G - Revision 4.01" (:linear #xE0000 #x20000 "4dps/4dps401e.bin"))
         ("4dps_15af" "AwardBIOS v4.50PG - Revision 1.5AF" (:linear #xE0000 #x20000 "4dps/4dps-v10.awa"))
         ("4dps_1096tjb" "AwardBIOS v4.51G - Revision 10/07/96 (Taken/J-Bond OEM)" (:linear #xE0000 #x20000 "4dps/PCI400.BIN"))
         ("4dps_171" "AwardBIOS v4.51G - Revision 1.71" (:linear #xE0000 #x20000 "4dps/4DPS_171.BIN"))
         ("4dps_400a" "AwardBIOS v4.51PG - Revision 4.00A (patched)" (:linear #xE0000 #x20000 "4dps/4dps400b.bin")))
  :aliases ("J-Bond PCI400-02" "Taken PCI400-4" "Funworld Photo Play 2000"))

(defpc "atc1415" "[UMC 8881] A-Trend ATC-1415"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #x4F0
  :devices (:nvr-at :umc-hb4 :umc-8886bf :intel-flash-bxt :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x0C :normal 1 2 3 4) (#x13 :normal 4 1 2 3) (#x14 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "atc1415/1415V330.ROM"))))

(defpc "84xxuuda" "[UMC 8881] Biostar MB-84xxUUD-A"
  :type :socket3-pci :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices (:nvr-at :umc-hb4 :umc-8886bf (:um866x :um8663bf) :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "84xxuuda/uud0520s.bin"))))

(defpc "pl4600c" "[UMC 8881] Compaq Presario 7100 Series 486"
  :type :socket3-pci :cpu (:socket3)
  :clock (20000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 65536 1024) :nvram 256
  :flags (:video :sound :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :video :gd5430-onboard-pci
  :sound :ess-1688-compaq
  :devices (:nvr-at :umc-hb4 :umc-8886af (:um866x :um8663af) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x10 :northbridge) (#x12 :southbridge) (#x13 :video))
  :bios ((nil nil (:linear #xE0000 #x20000 "pl4600c/SST29EE010.BIN")))
  :aliases ("MiTAC/Trigon PL4600C"))

(defpc "ecs486" "[UMC 8881] ECS Elite UM8810P-AIO"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci-legacy-only
  :devices (:nvr-at :umc-hb4 :umc-8886f (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x0F :ide) (#x0C :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0E :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "ecs486/8810AIO.32J"))))

(defpc "actionpc2600" "[UMC 8881] Epson ActionPC 2600"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 33333333) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 262144 1024) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami-trigem #x5A00) :kbc-p1 #x4F0
  :video :tgui9440-onboard-pci
  :devices (:nvr-at :umc-hb4 :umc-8886bf (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge 0 0 0 3) (#x12 :southbridge 1 2 3 4) (#x0E :video) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "actionpc2600/action2600.BIN")))
  :aliases ("Epson ActionPC 5500" "Epson Endeavor II" "TriGem SanJose" "TriGem TG486AP"))

(defpc "actiontower8400" "[UMC 8881] Epson ActionTower 7x00"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 262144 1024) :nvram 256
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami-trigem #x5A00) :kbc-p1 #xCF0
  :video :gd5430-onboard-pci
  :ide :ide-cmd640-pci
  :devices (:nvr-at :umc-hb4 :umc-8886f (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x15 :video) (#x16 :ide) (#x13 :normal 1 2 3 4) (#x14 :normal 2 3 4 1))
  :bios ((nil nil (:linear #xE0000 #x20000 "actiontower8400/V31C.ROM")))
  :aliases ("Epson ActionTower 7300" "Epson ActionTower 7500" "Epson ActionTower 8400"))

(defpc "m919" "[UMC 8881] PC Chips M919"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :vlb :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #x4F0
  :devices (:nvr-at :umc-hb4 :umc-8886af (:um866x :um8663bf) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x0E :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "m919/9190914s.rom"))))

(defpc "spc7700plw" "[UMC 8881] Samsung SPC7700P-LW"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices (:nvr-at :umc-hb4 :umc-8886af (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x0C :normal 2 3 4 1) (#x0D :normal 1 2 3 4) (#x0E :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "spc7700plw/77LW13FH.P24"))))

(defpc "hot433a" "[UMC 8881] Shuttle HOT-433A"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :umc-um8881 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (1024 262144 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices ((:nvr-at :is-award ?  nvr-at-zero-default  :  nvr-ami-1994) :umc-hb4 :umc-8886bf (:um8669f #x0) :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x12 :southbridge 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x0E :normal 3 4 1 2) (#x0F :normal 2 3 4 1))
  :bios (("hot433a" "AMIBIOS 5 (101094) - Revision 433AUS33" (:linear #xE0000 #x20000 "hot433/433AUS33.ROM"))
         ("hot433a_v451pg" "AwardBIOS v4.51PG - Revision 2.5 (by eSupport)" (:linear #xE0000 #x20000 "hot433/2A4X5H21.BIN"))))

(defpc "g486vpa" "[VIA VT82C496G] DFI G486VPA"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :via-vt82c496g :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :via-vt82c49x-pci-ide :via-vt82c505 (:pc873xx :pc87332 :pcx73xx-ide-sec :pcx730x-398) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "g486vpa/3.BIN"))))

(defpc "486vipio2" "[VIA VT82C496G] FIC 486-VIP-IO2"
  :type :socket3-pci :cpu (:socket3)
  :clock (25000000 50000000) :millivolts (3300 5000)
  :chipset :via-vt82c496g :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (1024 131072 1024) :nvram 256
  :flags (:gameport :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :via-vt82c49x-pci-ide :via-vt82c505 (:w837x7 :w83787f :w837x7-key-89 :w83xx7-ide-sec) :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "486vipio2/1175G701.BIN"))))

(defpc "itoxstar" "[STPC Client] DFI ITOX STAR"
  :type :stpc :cpu (:stpc)
  :clock (66666667 66666667) :multiplier (1.0 1.0)
  :chipset :stpc-client :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices ((:w83977 :w83977f :w83977-ami) :stpc-client :sst-flash-29ee020 :w83781d)
  :pci-config :type-1
  :pci-slots ((#x0B :northbridge) (#x0C :southbridge) (#x1F :normal 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "itoxstar/STARA.ROM")))
  :aliases ("DFI Tiger Star"))

(defpc "arb1423c" "[STPC Consumer-II] Acrosser AR-B1423C"
  :type :stpc :cpu (:stpc)
  :clock (66666667 66666667) :multiplier (2.0 2.0)
  :chipset :stpc-consumer-ii :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:apm :pci-internal :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices ((:w83977 :w83977f :w83977-ami) :stpc-consumer2 :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x0B :northbridge) (#x0C :southbridge) (#x1F :normal 1 0 0 0) (#x1E :normal 2 3 4 1) (#x1D :normal 3 4 1 2))
  :bios ((nil nil (:linear #xC0000 #x40000 "arb1423c/A1423C.v12"))))

(defpc "arb1479" "[STPC Consumer-II] Acrosser AR-B1479"
  :type :stpc :cpu (:stpc)
  :clock (66666667 66666667) :multiplier (2.0 2.0)
  :chipset :stpc-consumer-ii :bus (:isa :isa16 :ps2-ports :pci)
  :ram (32768 32768 32768) :nvram 256
  :flags (:apm :pci-internal :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices ((:w83977 :w83977f :w83977-ami) :stpc-consumer2 :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x0B :northbridge) (#x0C :southbridge) (#x1F :normal 1 0 0 0) (#x1E :normal 2 3 4 1) (#x1D :normal 3 4 1 2))
  :bios (("arb1479" "AMIBIOS 7 (040201) - Revision 1.01 (AR-B1479A)" (:linear #xC0000 #x40000 "arb1479/1479A.rom"))
         ("arb1479a10" "AMIBIOS 7 (040201) - Revision 1.0 (AR-B1479A)" (:linear #xC0000 #x40000 "arb1479/A1479Av10.rom"))
         ("arb1479b10" "AMIBIOS 7 (040201) - Revision 1.0 (AR-B1479B)" (:linear #xC0000 #x40000 "arb1479/A1479Bv10.rom"))
         ("arb1479b101" "AMIBIOS 7 (040201) - Revision 1.01 (AR-B1479B)" (:linear #xC0000 #x40000 "arb1479/1479b.rom"))
         ("arb1479d12" "AwardBIOS v6.00PG - Revision 1.2 (AR-B1479D)" (:linear #xC0000 #x40000 "arb1479/W1479D.v12"))))

(defpc "iach488" "[STPC Consumer-II] Lanner Electronics IAC-H488"
  :type :stpc :cpu (:stpc)
  :clock (66666667 66666667) :multiplier (2.0 2.0)
  :chipset :stpc-consumer-ii :bus (:isa :isa16 :ps2-ports)
  :ram (8192 131072 8192) :nvram 256
  :flags (:apm :pci-internal :ide-pri)
  :kbc-p1 #xCF0
  :devices ((:w83977 :w83977f :w83977-ami) :stpc-consumer2 :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x0B :northbridge) (#x0C :southbridge))
  :bios ((nil nil (:linear #xC0000 #x40000 "iach488/FH48800B.980"))))

(defpc "pcm9340" "[STPC Elite] Advantech PCM-9340"
  :type :stpc :cpu (:stpc)
  :clock (66666667 66666667) :multiplier (2.0 2.0)
  :chipset :stpc-elite :bus (:isa :isa16 :ps2-ports :pci)
  :ram (32768 98304 8192) :nvram 256
  :flags (:apm :pci-internal :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices ((:w83977 :w83977f :w83977-ami) (:w83977 :w83977f) :stpc-elite :sst-flash-29ee020)
  :pci-config :type-1
  :pci-slots ((#x0B :northbridge) (#x0C :southbridge) (#x1D :normal 4 1 2 3) (#x1E :normal 3 4 1 2) (#x1F :normal 2 3 4 1))
  :bios ((nil nil (:linear #xC0000 #x40000 "pcm9340/9340v110.bin"))))

(defpc "pcm5330" "[STPC Atlas] AAEON PCM-5330"
  :type :stpc :cpu (:stpc)
  :clock (66666667 66666667) :multiplier (2.0 2.0)
  :chipset :stpc-atlas :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (32768 131072 32768) :nvram 256
  :flags (:apm :pci-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:stpc-serial (:w83977 :w83977f :w83977-370 :w83977-ami :w83977-uart-force-sec) :stpc-atlas :sst-flash-29ee020)
  :pci-config :type-1
  :pci-slots ((#x0B :northbridge) (#x0C :southbridge) (#x0D :southbridge-ide) (#x0E :southbridge-usb 1 2 3 4) (#x13 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "pcm5330/5330_13b.bin"))))

(defpc "pat45pv" "[OPTi 571] TMC PAT45PV"
  :type :socket3-4 :cpu (:socket3 :socket4)
  :clock (33333333 66666667) :millivolts (5000 5000)
  :chipset :opti-571 :bus (:isa :isa16 :vlb)
  :ram (2048 65536 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "pat45pv/tmc-pat45pv.bin"))))

(defpc "v12p" "[i430LX] Acer V12P"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 196608 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-acer) :kbc-p1 #x4008F0
  :devices (:nvr-at :ide-isa :i430lx :sio-zb (:pc87310 :pc87310-ali) :amd-am28f010-flash)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x01 :scsi 1 4 3 2) (#x02 :southbridge 2 1 4 3) (#x03 :normal 3 2 1 4) (#x04 :normal 4 0 0 0) (#x05 :normal))
  :bios (("v12p" "Acer BIOS V1.2 - Revision R1.6" (:linear #xE0000 #x20000 "v12p/v12p_16.bin"))
         ("v12p_r14" "Acer BIOS V1.2 - Revision R1.4" (:linear #xE0000 #x20000 "v12p/v12p_14.bin")))
  :aliases ("Acer AcerPower 560"))

(defpc "excaliburpci" "[i430LX] AMI Excalibur PCI Pentium"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci-legacy-only
  :devices (:nvr-at (:fdc37c6xx :fdc37c665) :i430lx :sio-zb :intel-flash-bxt-ami)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x03 :ide) (#x0F :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0D :normal 3 4 1 2) (#x02 :southbridge))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "excaliburpci/S701P.ROM")))
  :aliases ("AMI S701"))

(defpc "p5mp3" "[i430LX] ASUS P/I-P5MP3"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :pci)
  :ram (2048 196608 2048) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:nvr-at :fdc-at :i430lx :sio-zb :catalyst-flash)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x05 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x03 :normal 3 4 1 2) (#x02 :southbridge))
  :bios (("p5mp3" "AwardBIOS v4.50 - Revision 0205" (:linear #xE0000 #x20000 "p5mp3/0205.bin"))
         ("p5mp3_0402" "AwardBIOS v4.51G - Revision 0402 (Beta)" (:linear #xE0000 #x20000 "p5mp3/0402.001"))))

(defpc "opti560l" "[i430LX] Dell OptiPlex 560/L"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:video :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :gd5430-onboard-pci
  :devices (:nvr-at :ide-pci :i430lx :sio-zb (:i82091aa :i82091aa-022) :intel-flash-bxt-ami)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x03 :video 3 3 3 3) (#x07 :normal 1 4 3 2) (#x02 :southbridge))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "opti560l/560L_A06.ROM"))))

(defpc "586is" "[i430LX] Gigabyte GA-586IS"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :pci)
  :ram (2048 196608 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sio-zb :intel-flash-bxt :i430lx)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3) (#x07 :scsi 1 2 3 4) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "586is/IS.34")))
  :aliases ("Gigabyte GA-5IS"))

(defpc "valuepointp60" "[i430LX] IBM PS/ValuePoint P60"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 60000000) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:video :ide-pri)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :video :mach32-onboard-pci
  :devices (:nvr-at :ide-pci :sio (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt-ami :i430lx)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x03 :video 3 3 3 3) (#x06 :normal 3 2 1 4) (#x0E :normal 2 1 3 4) (#x0C :normal 1 3 2 4) (#x02 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "valuepointp60/1006AV0M.BIO")))
  :aliases ("Intel Robin ACE"))

(defpc "batman" "[i430LX] Intel Premiere/PCI"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x1030
  :devices (:nvr-at :ide-pci :sio-zb (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt-ami :i430lx)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x06 :normal 3 2 1 4) (#x0E :normal 2 1 3 4) (#x0C :normal 1 3 2 4) (#x02 :southbridge))
  :bios (("batman" "Intel AMIBIOS - Revision 1.00.08.AF1" (:intel-inverted #x20000 "batman/1008AF1_.BIO"))
         ("dellxp60" "AMIBIOS 111192 - Revision A08 (Dell Dimension XPS P60)" (:linear-inverted #xE0000 #x20000 "batman/XP60-A08.ROM"))
         ("ambradp60" "Intel AMIBIOS - Revision 1.00.04.AF1P (AMBRA DP60 PCI)" (:intel-inverted #x20000 "batman/1004AF1P.BIO")))
  :aliases ("Intel Batman" "Dell Dimension XPS P60" "AMBRA DP60 PCI"))

(defpc "revenge" "[i430LX] Intel Premiere/PCI ED"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :ide :ide-rz1000-pci-single-channel
  :devices (:nvr-at :ide-pci-2ch :sio-zb (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :intel-flash-bxt-ami :i430lx)
  :pci-config :type-2pci-switch
  :pci-slots ((#x00 :northbridge) (#x01 :ide) (#x06 :normal 3 2 1 4) (#x0E :normal 2 1 3 4) (#x0C :normal 1 3 2 4) (#x02 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "revenge/1013af2_.bio")))
  :aliases ("Intel Batman's Revenge" "Intel Premiere/PCI Expandable Desktop"))

(defpc "m5pe" "[i430LX] Micronics M5Pe"
  :type :socket4 :cpu (:socket4)
  :clock (50000000 60000000) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :eisa :pci)
  :ram (2048 196608 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :devices (:nvr-at :ide-pci :i430lx :pceb :esc (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x0F :normal 1 2 3 4) (#x0C :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x01 :southbridge))
  :bios (("m5pe" "PhoenixBIOS for Pentium 1.00 - Revision M5PE-06 (No PS/2 mouse support)" (:linear-inverted #xE0000 #x20000 "m5pe/M5PE_06.BIN"))
         ("m5pe_01" "PhoenixBIOS for Pentium 1.00 - Revision M5PE-01 (No PS/2 mouse support)" (:linear-inverted #xE0000 #x20000 "m5pe/M5PE_01.BIN"))
         ("m5pe_03" "PhoenixBIOS for Pentium 1.00 - Revision M5PE-03 (No PS/2 mouse support)" (:linear-inverted #xE0000 #x20000 "m5pe/M5PE_03.BIN"))
         ("m5pe_t53" "PhoenixBIOS for Pentium 1.00 - Revision M5PE-T53 (IBM)" (:linear-inverted #xE0000 #x20000 "m5pe/M5PE_T53.BIN")))
  :aliases ("IBM PC Server 300 (type 8640)"))

(defpc "m5pi" "[i430LX] Micronics M5Pi"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :ide :ide-w83769f-pci-single-channel
  :devices (:nvr-at :i430lx :sio-zb (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :intel-flash-bxt-ami)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x01 :ide) (#x0F :normal 1 2 3 4) (#x0C :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x02 :southbridge))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "m5pi/M5PI10R.BIN"))))

(defpc "pb520r" "[i430LX] Packard Bell PB520R"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :intel-430lx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 139264 2048) :nvram 128
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :gd5434-onboard-pci
  :ide :ide-cmd640-pci-single-channel-legacy-only
  :devices (:nvr-at :i430lx :sio-zb (:i82091aa :i82091aa-022 :i82091aa-ide-sec) :intel-flash-bxt-ami)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x01 :ide) (#x03 :video 3 3 3 3) (#x06 :normal 3 2 1 4) (#x0E :normal 2 1 3 4) (#x0C :normal 1 3 2 4) (#x02 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "pb520r/1009bc0r.bio")))
  :aliases ("Packard Bell Robin LC" "Intel Robin LC"))

(defpc "pci58pl" "[OPTi 571] TMC PCI58PL"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000)
  :chipset :opti-571 :bus (:isa :isa16 :vlb :pci)
  :ram (2048 65536 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 5 6 7 8) (#x13 :normal 9 10 11 12) (#x14 :normal 13 14 15 16))
  :bios (("pci58pl" "AwardBIOS v4.50G - Revision D2-ZZ" (:linear #xE0000 #x20000 "pci58pl/PCI58PL-0.00_D2-ZZ.bin"))
         ("pci58pl_d1" "AwardBIOS v4.50G - Revision D1-ZZ" (:linear #xE0000 #x20000 "pci58pl/586-014914716.BIN"))))

(defpc "excalibur" "[OPTi 597] AMI Excalibur VLB"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 60000000) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :opti-597 :bus (:isa :isa16 :ps2-ports :vlb)
  :ram (2048 65536 2048) :nvram 128
  :flags (:ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x5000) :kbc-p1 #x44F0
  :ide :ide-opti611-vlb
  :devices (:nvr-at :opti5x7 (:fdc37c6xx :fdc37c661))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "excalibur/S75P.ROM")))
  :aliases ("AMI S75"))

(defpc "globalyst330_p5" "[OPTi 597] AT&T Globalyst 330 (Pentium)"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :opti-597 :bus (:isa :isa16 :vlb :pci)
  :ram (2048 65536 2048) :nvram 128
  :flags (:apm)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 5 6 7 8) (#x13 :normal 9 10 11 12) (#x14 :normal 13 14 15 16))
  :bios ((nil nil (:linear #xE0000 #x20000 "globalyst330_p5/MiTAC_PB5500C_v1.02_120794_ATT.BIN"))))

(defpc "p5vl" "[OPTi 597] Supermicro P5VL-PCI"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :opti-597 :bus (:isa :isa16 :vlb :pci)
  :ram (2048 131072 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 5 6 7 8) (#x13 :normal 9 10 11 12) (#x14 :normal 13 14 15 16))
  :bios ((nil nil (:linear #xE0000 #x20000 "p5vl/SM507.ROM"))))

(defpc "pat58pv" "[OPTi 597] TMC PAT58PV"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :opti-597 :bus (:isa :isa16 :vlb)
  :ram (2048 65536 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "pat58pv/111192.bin"))))

(defpc "excaliburpci2" "[SiS 501] AMI Excalibur PCI-II Pentium ISA"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :sis-501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x5200) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci-legacy-only
  :devices (:nvr-at (:fdc37c6xx :fdc37c665) :sis-85c50x :intel-flash-bxt-ami)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x08 :ide) (#x0A :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0C :normal 3 4 1 2) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "excaliburpci2/S722P.ROM")))
  :aliases ("AMI S722"))

(defpc "p5sp4" "[SiS 501] ASUS PCI/I-P5SP4"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :sis-501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci
  :devices (:nvr-at :sis-85c50x (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :ide 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p5sp4/0106.001"))))

(defpc "ecs50x" "[SiS 501] ECS SI5PI AIO"
  :type :socket4 :cpu (:socket4)
  :clock (60000000 66666667) :millivolts (5000 5000) :multiplier (-1 -1)
  :chipset :sis-501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci
  :devices (:nvr-at :sis-85c50x (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :ide 1 2 3 4) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x0D :normal 3 4 1 2) (#x0F :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "ecs50x/ECSSi5piaio.BIN"))))

(defpc "pci56001" "[OPTi 571] Taken PCI560-01"
  :type :socket4-5 :cpu (:socket4 :socket5-7)
  :clock (50000000 66666667) :millivolts (3520 5000) :multiplier (1.0 1.5)
  :chipset :opti-571 :bus (:isa :isa16 :pci)
  :ram (2048 131072 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 5 6 7 8) (#x13 :normal 9 10 11 12) (#x14 :normal 13 14 15 16))
  :bios ((nil nil (:linear #xE0000 #x20000 "pci56001/AWARD_ISA_PCI_586_non_PNP_SN_013870745_1994.BIN"))))

(defpc "celebris5xx" "[VLSI SuperCore] DEC Celebris 5xx"
  :type :socket4-5 :cpu (:socket4 :socket5-7)
  :clock (50000000 66666667) :millivolts (3520 5000) :multiplier (1.0 2.0) :not-cpu (:cpu-cx6x86)
  :chipset :vlsi-supercore :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 262144 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci
  :devices (:vl82c59x :intel-flash-bxt (:fdc37c6xx :fdc37c665))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x08 :ide 4 1 2 3) (#x09 :video 4 1 2 3) (#x0B :normal 1 3 2 1) (#x0C :normal 2 1 3 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "celebris5xx/CELEBRIS.ROM"))))

(defpc "p54np4" "[i430NX] ASUS PCI/I-P54NP4"
  :type :socket5 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5)
  :chipset :intel-430nx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ide-vlb :i430nx :sio-zb (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt)
  :pci-config :type-2can-switch-type
  :pci-slots ((#x00 :northbridge) (#x07 :normal 1 2 3 4) (#x06 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x04 :normal 4 1 2 3) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "p54np4/asus-642accdebcb75833703472.bin"))))

(defpc "p54np4d" "[i430NX] ASUS PCI/I-P54NP4D"
  :type :socket5 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5)
  :chipset :intel-430nx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :ide-vlb :i430nx :sio-a (:ioapic-validated-up :ioapic-topology-up-apic-default :ioapic-variant-esc) (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt)
  :pci-config :type-2can-switch-type
  :pci-slots ((#x00 :northbridge) (#x07 :normal 1 2 3 4) (#x06 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x04 :normal 4 1 2 3) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "p54np4d/IN5I0207.AWD"))))

(defpc "586ip" "[i430NX] Gigabyte GA-586IP"
  :type :socket5 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5)
  :chipset :intel-430nx :bus (:isa :isa16 :pci)
  :ram (2048 262144 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :fdc-at :sio-zb :intel-flash-bxt :i430nx)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3) (#x07 :scsi 1 2 3 4) (#x02 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "586ip/IP.20"))))

(defpc "plato" "[i430NX] Intel Premiere/PCI II"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430nx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #x1030
  :ide :ide-rz1000-pci-single-channel
  :devices (:nvr-at :ide-pci-2ch :sio-zb (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :intel-flash-bxt-ami :i430nx)
  :pci-config :type-2pci-switch
  :pci-slots ((#x00 :northbridge) (#x01 :ide) (#x06 :normal 3 2 1 4) (#x0E :normal 2 1 3 4) (#x0C :normal 1 3 2 4) (#x02 :southbridge))
  :bios (("plato" "Intel AMIBIOS - Revision 1.00.16.AX1" (:intel-inverted #x20000 "plato/1016ax1_.bio"))
         ("ambradp90" "Intel AMIBIOS - Revision 1.00.02.AX1P (AMBRA DP90 PCI)" (:intel-inverted #x20000 "plato/1002AX1P.BIO"))
         ("dellplato" "Intel AMIBIOS - Revision 1.00.16.AX1J (Dell Dimension XPS P___)" (:intel-inverted #x20000 "plato/1016AX1J.BIO")))
  :aliases ("Intel Plato" "Dell Dimension XPS P___" "Ambra DP90 PCI"))

(defpc "td3" "[i430NX] Intergraph TD-3"
  :type :socket5 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (3380 3520) :multiplier (1.5 1.5)
  :chipset :intel-430nx :bus (:isa :isa16 :ps2-ports :eisa :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:nic-pri :apm :scsi)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :net :pcnet-am79c970a-onboard
  :scsi :ncr53c810-onboard-pci
  :devices (:nvr-at :i430nx :pceb :esc (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x05 :normal 1 2 3 4) (#x08 :normal 3 4 1 2) (#x09 :normal 2 3 4 1) (#x06 :scsi 4 0 0 0) (#x07 :network 1 0 0 0))
  :bios (("td3" "AMI WinBIOS (081594) - Revision 5890H" (:linear #xC0000 #x40000 "td3/5890H.ROM"))
         ("td3_g" "AMI WinBIOS (081594) - Revision 5890G" (:linear #xC0000 #x40000 "td3/5890G.ROM")))
  :aliases ("Intergraph MSMT282"))

(defpc "d823" "[i430NX] Siemens-Nixdorf D823"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430nx :bus (:isa :isa16 :ps2-ports :eisa :pci)
  :ram (8192 262144 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :ide :ide-rz1000-pci
  :devices (:nvr-at :i430nx :pceb :esc (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-2
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :ide) (#x0F :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0D :normal 3 4 1 2))
  :bios (("d823_112" "PhoenixBIOS 4.0 - Revision 1.12.823" (:linear #xE0000 #x20000 "d823/d823_112.bin")))
  :aliases ("Siemens-Nixdorf PCD-5T" "Siemens-Nixdorf Primergy 350"))

(defpc "d842" "[i430NX] Siemens-Nixdorf D842"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430nx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at) :kbc-p1 #xCF0
  :devices (:nvr-at :ide-pci-2ch :i430nx :sio-zb (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-2no-irq-steering
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x03 :video 4 0 0 0) (#x0C :normal 1 3 2 4) (#x0E :normal 2 1 3 4))
  :bios (("d842" "PhoenixBIOS Pentium 1.03 - Revision 1.10.842" (:linear #xE0000 #x20000 "d842/d842_jun98_1.bin"))
         ("d842_103" "PhoenixBIOS Pentium 1.03 - Revision 1.03.842" (:linear #xE0000 #x20000 "d842/d842.BIN"))
         ("d842_109" "PhoenixBIOS Pentium 1.03 - Revision 1.09.842" (:linear #xE0000 #x20000 "d842/d842_jul96.bin"))
         ("d842_105" "PhoenixBIOS 4.04 - Revision 1.05.842" (:linear #xE0000 #x20000 "d842/d842_mar96.bin"))
         ("d842_106" "PhoenixBIOS 4.04 - Revision 1.06.842" (:linear #xE0000 #x20000 "d842/d842_apr98.bin"))
         ("d842_107" "PhoenixBIOS 4.04 - Revision 1.07.842" (:linear #xE0000 #x20000 "d842/d842_jun98.BIN"))))

(defpc "tek932" "[i430NX] Teknor TEK-932"
  :type :socket5 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5)
  :chipset :intel-430nx :bus (:isa :isa16 :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:ps2-kbc :apm :ide-pri)
  :kbc (:kbc-at :kbc-ven-ami #x5200) :kbc-p1 #x44F0
  :devices (:nvr-at :i430nx :sio-zb :ide-vlb (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-pri) :intel-flash-bxt-ami)
  :pci-config :type-2can-switch-type
  :pci-slots ((#x00 :northbridge) (#x02 :southbridge) (#x0F :normal 2 3 4 1) (#x0E :normal 3 4 1 2) (#x0D :normal 4 1 2 3) (#x0C :normal 1 3 2 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "tek932/B932_019.BIN"))))

(defpc "acerv30" "[i430FX] Acer V30"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-acer) :kbc-p1 #x4008F0
  :devices (:nvr-at :i430fx :piix (:fdc37c6xx :fdc37c665) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x12 :normal 1 2 3 4) (#x11 :normal 2 3 4 1) (#x14 :normal 3 4 1 2) (#x13 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "acerv30/V30R01N9.BIN"))))

(defpc "apollo" "[i430FX] AMI Apollo"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:pc873xx :pc87332 :pcx730x-398) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "apollo/S728P.ROM")))
  :aliases ("AMI S728"))

(defpc "optiplexgxl" "[i430FX] Dell OptiPlex GXL/GXM"
  :type :socket5 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:video :sound :apm :ide-pri :ide-sec)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :video :s3-trio64vplus-onboard-pci
  :sound :sb-vibra16s-onboard
  :devices (:nvr-at :i430fx :piix (:pc873xx :pc87332 :pcx730x-02e) :dell-jumper :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0D :normal 3 4 2 1) (#x10 :video) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "optiplexgxl/DELL.ROM"))))

(defpc "pt2000" "[i430FX] FIC PT-2000"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:pc873xx :pc87332 :pcx730x-398) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x07 :southbridge))
  :bios (("pt2000" "AwardBIOS v4.50GP - Revision T1.01" (:linear #xE0000 #x20000 "ficpt2000/PT2000_v1.01.BIN"))
         ("pt2000_451pg" "AwardBIOS v4.51PG - Revision 3.072C806" (:linear #xE0000 #x20000 "ficpt2000/3072c806.bin"))))

(defpc "morrison32" "[i430FX] HP Pavilion 50x0/70xx"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio32-onboard-pci
  :sound :cs4232-onboard
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "morrison32/1011BT0L.BIO")))
  :aliases ("Intel Morrison32"))

(defpc "pc330_65x6" "[i430FX] IBM PC 3x0 (type 65x6)"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 0
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64-onboard-pci
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :video 4 0 0 0) (#x0B :normal 1 2 3 4) (#x11 :normal 1 3 2 4) (#x13 :normal 2 1 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "pc330_65x6/intel.bin")))
  :aliases ("Intel Morrison64"))

(defpc "zappa" "[i430FX] Intel Advanced/ZP"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 3 4 1 2) (#x0F :normal 2 3 4 1) (#x07 :southbridge))
  :bios (("zappa" "Intel AMIBIOS - Revision 1.00.06.BS0" (:intel-inverted #x20000 "zappa/1006bs0_.bio"))
         ("zappa_gw2k" "Intel AMIBIOS - Revision 1.00.11.BS0T (Gateway 2000)" (:intel-inverted #x20000 "zappa/1011BS0T.BIO")))
  :aliases ("Intel Zappa" "Gateway 2000 Zappa"))

(defpc "powermatev" "[i430FX] NEC PowerMate Vxxx"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:gameport :sound :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :sound :opti-82c930
  :devices (:nvr-at :i430fx :piix (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :normal) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1))
  :bios (("powermatev" "PhoenixBIOS Version 4.05.V - Revision 00.04.15" (:linear #xE0000 #x20000 "powermatev/B50NM00V.ROM"))
         ("powermatev_122195" "PhoenixBIOS Version 4.05.M - Revision 00.04.08" (:linear #xE0000 #x20000 "powermatev/B50NM00M.ROM")))
  :aliases ("BCM FM540"))

(defpc "pb570" "[i430FX] Packard Bell PB570"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :gd5434-onboard-pci
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0B :normal 3 2 1 4) (#x11 :normal 1 3 2 4) (#x13 :normal 2 1 3 4) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "pb570/1007BY0R.BIO")))
  :aliases ("Packard Bell PB580" "Packard Bell PB590" "Packard Bell PB620" "Packard Bell PB630" "Packard Bell PB650" "Packard Bell Hillary" "Intel Hillary"))

(defpc "sjp54csr" "[i430FX] Suk Jung SJ-P54CSR-100"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:um866x :um8663af) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :normal 2 3 4 1) (#x09 :normal 3 4 1 2) (#x0A :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "sjp54csr/suk-jung-p54csr-100-lg28c010-at-dip32-6a497095d09a4579208079.BIN"))))

(defpc "hawk" "[i430FX] TriGem Hawk"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami-trigem :kbc-flag-is-green #x5A00) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "hawk/HAWK.ROM")))
  :aliases ("TriGem GEM4570" "TriGem TG2304"))

(defpc "ncselp90" "[OPTi 547] NCS Elegance Pentium 90"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0)
  :chipset :opti-547 :bus (:isa :isa16 :ps2-ports :vlb :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4D00) :kbc-p1 #xCF0
  :ide :ide-opti611-vlb
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :ide-vlb-2ch)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "ncselp90/elegancep90.bin")))
  :aliases ("Northgate Computer Systems Elegance Pentium 90"))

(defpc "pci54pl" "[OPTi 571] TMC PCI54PL"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5)
  :chipset :opti-571 :bus (:isa :isa16 :vlb :pci)
  :ram (2048 131072 2048) :nvram 128
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 5 6 7 8) (#x13 :normal 9 10 11 12) (#x14 :normal 13 14 15 16))
  :bios ((nil nil (:linear #xE0000 #x20000 "pci54pl/PCI58PL.BIN"))))

(defpc "hot543" "[OPTi 597] Shuttle HOT-543"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0)
  :chipset :opti-597 :bus (:isa :isa16 :vlb :pci)
  :ram (2048 131072 2048) :nvram 128
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :devices (:nvr-at :opti5x7-pci :opti822 :sst-flash-29ee010 :fdc-at)
  :pci-config :type-1
  :pci-slots ((#x10 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "hot543/543_R21.BIN"))))

(defpc "pat54pv" "[OPTi 597] TMC PAT54PV"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-k5 :cpu-5k86)
  :chipset :opti-597 :bus (:isa :isa16 :vlb)
  :ram (2048 65536 2048) :nvram 128
  :flags (:ps2-kbc)
  :kbc (:kbc-at :kbc-ven-ami #x5000) :kbc-p1 #x44F0
  :devices (:nvr-at :opti5x7 :fdc-at)
  :bios ((nil nil (:linear #xF0000 #x10000 "pat54pv/PAT54PV.bin")))
  :aliases ("Canon PAT54PV" "Canon Computer Systems PAT54PV"))

(defpc "acerm1" "[OPTi Viper] Acer M1"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-cx6x86)
  :chipset :opti-viper :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 524288 4096) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-acer) :kbc-p1 #x4008F0
  :ide :ide-cmd646
  :devices (:nvr-at :opti55x-noide (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :normal 1 2 3 4) (#x03 :normal 2 3 4 1) (#x04 :normal 3 4 1 2) (#x05 :normal 4 1 2 3) (#x06 :ide) (#x07 :scsi 4 0 0 0))
  :bios ((nil nil (:linear #xE0000 #x20000 "acerm1/acerm1.bin"))))

(defpc "g586opa" "[OPTi Viper] DFI G586OPA"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-cx6x86)
  :chipset :opti-viper :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 131072 4096) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :ide :ide-pc87410
  :devices (:nvr-at :opti55x-noide (:pc873xx :pc87332 :pcx730x-398) :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :normal 2 3 4 1) (#x03 :normal 3 4 1 2) (#x04 :normal 4 1 2 3) (#x05 :normal 1 2 3 4) (#x0F :ide 4 0 0 0))
  :bios ((nil nil (:linear #xE0000 #x20000 "g586opa/G586opa8.bin"))))

(defpc "bristol" "[OPTi Viper] TriGem Bristol"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-winchip :cpu-winchip2 :cpu-cx6x86)
  :chipset :opti-viper :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 131072 4096) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami-trigem #x5A00) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci
  :devices (:nvr-at :opti55x-noide (:fdc37c6xx :fdc37c665) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :normal 2 3 4 1) (#x03 :normal 3 4 1 2) (#x04 :normal 4 1 2 3) (#x08 :ide))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "bristol/GEM4530.ROM")))
  :aliases ("TriGem GEM4530"))

(defpc "p54sp4" "[SiS 501] ASUS PCI/I-P54SP4"
  :type :socket5 :cpu (:socket5-7)
  :clock (40000000 66666667) :millivolts (3380 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-k5 :cpu-5k86)
  :chipset :sis-501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci
  :devices (:nvr-at :sis-85c50x (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :ide 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p54sp4/SI5I0204.AWD")))
  :aliases ("President Technology P54SP4"))

(defpc "sq588" "[SiS 501] BCM SQ-588"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-pentiummmx)
  :chipset :sis-501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci-single-channel
  :devices (:nvr-at :sis-85c50x (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :ide 1 2 3 4) (#x0D :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x11 :normal 3 4 1 2) (#x13 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "sq588/sq588b03.rom"))))

(defpc "p54sps" "[SiS 501] Gemlight GMB-P54SPS"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-pentiummmx)
  :chipset :sis-501 :bus (:isa :isa16 :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #x4F0
  :devices (:nvr-at :sis-85c50x :ide-pci-2ch (:w837x7 :w83787f :w837x7-key-89) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x06 :normal 1 2 3 4) (#x07 :normal 2 3 4 1) (#x08 :normal 3 4 1 2) (#x09 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p54sps/35s106.bin"))))

(defpc "ms5109" "[SiS 501] MSI MS-5109"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-pentiummmx)
  :chipset :sis-501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 1024) :nvram 128
  :flags (:ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-w83769f-pci
  :devices (:nvr-at :sis-85c50x (:w837x7 :w83787f :w837x7-key-89) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x07 :ide) (#x0D :normal 1 3 2 4) (#x0F :normal 2 1 3 4) (#x11 :normal 3 3 2 4) (#x13 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "ms5109/A778.ROM"))))

(defpc "torino" "[SiS 5501] Olivetti Torino"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 1.5) :not-cpu (:cpu-pentiummmx)
  :chipset :sis-5501 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 4096) :nvram 128
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami-trigem :kbc-flag-is-green #x5A00) :kbc-p1 #x4F0
  :video :tgui9660-onboard-pci
  :ide :ide-um8673f
  :devices (:nvr-at :sis-550x-85c503 (:fdc37c6xx :fdc37c665) :intel-flash-bxt-ami)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x08 :video) (#x03 :normal 1 2 3 4) (#x0A :normal 4 1 2 3) (#x0B :normal 3 4 1 2))
  :bios ((nil nil (:linear-inverted #xE0000 #x20000 "torino/PER113.ROM")))
  :aliases ("TriGem Torino" "Olivetti BA2199" "Olivetti BA2259" "Olivetti M4-xxx"))

(defpc "pl5600d" "[UMC 889x] Compaq Presario 7100 Series 586"
  :type :socket5 :cpu (:socket5-7)
  :clock (40000000 66666667) :millivolts (3380 3600) :multiplier (1.5 2.0)
  :chipset :umc-um8890bf :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 131072 2048) :nvram 128
  :flags (:video :sound :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :video :s3-trio64-onboard-pci
  :sound :ess-1688-compaq
  :devices (:nvr-at :umc-8890 :umc-8886af :sst-flash-29ee010 (:um866x :um8663af))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x12 :southbridge) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x13 :video))
  :bios ((nil nil (:linear #xE0000 #x20000 "pl5600d/586_B1.140")))
  :aliases ("MiTAC/Trigon PL5600D-I"))

(defpc "hot539" "[UMC 889x] Shuttle HOT-539"
  :type :socket5 :cpu (:socket5-7)
  :clock (40000000 66666667) :millivolts (3380 3600) :multiplier (1.5 2.0) :not-cpu (:cpu-k5 :cpu-5k86)
  :chipset :umc-um8890bf :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 262144 1024) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :umc-8890 :umc-8886af :sst-flash-29ee010 (:um866x :um8663af))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x12 :southbridge) (#x0C :normal 1 2 3 4) (#x15 :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x16 :normal 2 3 4 1) (#x0E :normal 3 4 1 2) (#x0F :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "hot539/539_R17.ROM"))))

(defpc "bravoms586" "[VLSI SuperCore] AST Bravo MS"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-cx6x86)
  :chipset :vlsi-supercore :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 262144 4096) :nvram 128
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #xCF0
  :video :gd5434-onboard-pci
  :ide :ide-cmd640-pci-single-channel
  :devices (:vl82c59x :intel-flash-bxt (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec) :ast-readout :ast-nvr)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x06 :ide 2 0 0 0) (#x08 :video 4 0 0 0) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3))
  :bios (("bravoms586" "Award AST BIOS - Revision 2.02 (December 1995)" (:linear #xE0000 #x20000 "bravoms586/bravoms586-v202.bin"))
         ("bravoms586_103" "Award AST BIOS - Revision 1.03 (November 1994)" (:linear #xE0000 #x20000 "bravoms586/asttest.bin")))
  :aliases ("AST Bravo MS-T" "AST Bravo MS-L" "AST Rattler"))

(defpc "m54si" "[VLSI SuperCore] Micronics M54Si"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-cx6x86)
  :chipset :vlsi-supercore :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 262144 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x21400) :kbc-p1 #xCF0
  :ide :ide-cmd640-pci-single-channel
  :devices (:vl82c59x :intel-flash-bxt (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :ide) (#x10 :normal 1 2 3 4) (#x11 :normal 2 3 4 1) (#x12 :normal 3 4 1 2))
  :bios (("m54si" "PhoenixBIOS 4.04 - Revision M54Si-03" (:linear #xE0000 #x20000 "m54si/M54SI.03"))
         ("diablo" "PhoenixBIOS 4.04 - Revision M54Si-09pm (Micron OEM)" (:linear #xE0000 #x20000 "m54si/M54si_09.pm")))
  :aliases ("Micron Diablo" "Micron MBD001013-xx"))

(defpc "pb600" "[VLSI SuperCore] Packard Bell PB600"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0)
  :chipset :vlsi-supercore :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 270336 4096) :nvram 128
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :gd5430-onboard-pci
  :ide :ide-cmd640-pci
  :devices (:vl82c59x :intel-flash-bxt (:fdc37c6xx :fdc37c665) :phoenix-486-jumper-pci-pb600)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x06 :southbridge) (#x0A :video 4 0 0 0) (#x0D :ide 4 0 0 0) (#x0B :normal 3 4 1 2) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1))
  :bios ((nil nil (:linear #xE0000 #x20000 "pb600/BIOS.ROM")))
  :aliases ("Packard Bell Agoura" "Packard Bell Wildcat"))

(defpc "globalyst620" "[VLSI Wildcat] AT&T Globalyst 620"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0) :not-cpu (:cpu-cx6x86)
  :chipset :vlsi-wildcat :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 393216 4096) :nvram 128
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-phoenix #x12900) :kbc-p1 #xCF0
  :video :s3-trio64-onboard-pci
  :ide :ide-cmd640-pci-single-channel-legacy-only
  :devices (:vl82c59x-wildcat :intel-flash-bxt (:fdc37c6xx :fdc37c665 :fdc37c6xx-ide-sec))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0F :video) (#x10 :ide) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "globalyst620/p107.bin")))
  :aliases ("AT&T Globalyst 630" "NCR 3248" "NCR 3348"))

(defpc "g586vpmc" "[VLSI Wildcat] DFI G586VPM (rev. C)"
  :type :socket5 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.0)
  :chipset :vlsi-wildcat :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 262144 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :ide :ide-cmd646
  :devices (:vl82c59x-wildcat :sst-flash-29ee010 (:pc873xx :pc87332 :pcx730x-398))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x06 :normal 3 4 1 2) (#x08 :normal 4 1 2 3) (#x0A :ide))
  :bios ((nil nil (:linear #xE0000 #x20000 "g586vpmc/Vpm_c3.bin"))))

(defpc "p54tp4xe" "[i430FX] ASUS P/I-P55TP4XE"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3600) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x07 :southbridge))
  :bios (("p54tp4xe" "AwardBIOS v4.51PG - Revision 0302" (:linear #xE0000 #x20000 "p54tp4xe/t15i0302.awd"))
         ("p54tp4xe_mr" "MR BIOS V3.30" (:linear #xE0000 #x20000 "p54tp4xe/TRITON.BIO"))))

(defpc "exp8551" "[i430FX] DataExpert EXP8551"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:w837x7 :w83787f :w837x7-key-89) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x13 :normal 2 3 4 1) (#x14 :normal 1 2 3 4) (#x12 :normal 3 4 1 2) (#x11 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "exp8551/AMI20.BIO"))))

(defpc "holly" "[i430FX] HP Pavilion 51xx"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64vplus-onboard-pci
  :sound :cs4232-onboard
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "holly/1005CA2L.BIO")))
  :aliases ("HP Pavilion 7070" "HP Pavilion 7090" "HP Pavilion 71xx (Holly)" "HP Holly"))

(defpc "vectra500mt" "[i430FX] HP Vectra 500 Series xxx/MT"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 512
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64-onboard-pci
  :devices (:i430fx :piix (:fdc37c93x :fdc37xxx2 :fdc37c93x-normal) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :southbridge) (#x0D :video) (#x06 :normal 1 2 3 4) (#x07 :normal 2 3 4 1) (#x08 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "vectra500mt/GJ0718.FUL"))))

(defpc "vectra52" "[i430FX] HP Vectra VE 5/xxx Series 2"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :video :gd5436-onboard-pci
  :devices (:i430fx :piix (:pc87306 :pcx730x-phoenix-42) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :southbridge) (#x0D :video) (#x06 :normal 1 2 3 4) (#x07 :normal 2 3 4 1) (#x08 :normal 3 4 1 2))
  :bios (("vectra52_0705" "PhoenixBIOS 4.05.Z - Revision GU.07.05 (08/06/96)" (:linear #xE0000 #x20000 "vectra52/GU0705US.FUL"))
         ("vectra52_0702" "PhoenixBIOS 4.05.K.00 - Revision GU.07.02 (01/25/96)" (:linear #xE0000 #x20000 "vectra52/d3653.bin"))))

(defpc "vectra54" "[i430FX] HP Vectra VL 5/xxx Series 4"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 512
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64-onboard-pci
  :devices (:i430fx :piix (:fdc37c93x :fdc37xxx2 :fdc37c93x-normal) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :southbridge) (#x0D :video) (#x06 :normal 1 2 3 4) (#x07 :normal 2 3 4 1) (#x08 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "vectra54/GT0724.22")))
  :aliases ("HP Chimay"))

(defpc "ibm_pc700_6877_6887" "[i430FX] IBM PC 7x0 (type 68x7)"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86 :cpu-winchip :cpu-winchip2 :cpu-pentiummmx)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (16384 131072 8192) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64vplus-onboard-pci
  :devices (:catalyst-28f020-flash (:nmc93cxx :&params) :i430fx :piix-rev02 (:pc87306 :pcx730x-ami) :ps2-nvr-8kb :ibm-pc700-readout :ibm-pc700-power)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x06 :normal 3 4 1 2) (#x07 :normal 2 3 4 1) (#x09 :normal 1 2 3 4) (#x08 :video 1 0 0 0))
  :bios ((nil nil (:linear #xC0000 #x40000 "ibm_pc700/LQKT47A.BIN")))
  :aliases ("IBM PC 730 type 6877" "IBM PC 750 type 6887"))

(defpc "atlantis" "[i430FX] Intel Advanced/AS"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :mach64ct-onboard
  :sound :cs4232-onboard
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3))
  :bios ((nil nil (:intel-inverted #x20000 "atlantis/1007CL0_.BIO")))
  :aliases ("Intel Atlantis"))

(defpc "thor" "[i430FX] Intel Advanced/ATX"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64vplus-onboard-pci
  :sound :cs4232-onboard
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 2 1) (#x10 :normal 4 3 2 1) (#x07 :southbridge))
  :bios (("thor" "Intel AMIBIOS - Revision 1.00.06.CN0" (:intel-inverted #x20000 "thor/1006cn0_.bio"))
         ("gw2katx" "Intel AMIBIOS - Revision 1.00.03.CN0T (Gateway 2000)" (:intel-inverted #x20000 "thor/1003CN0T.BIO"))
         ("mrthor" "MR BIOS V3.28" (:linear #xE0000 #x20000 "thor/mr_atx.bio")))
  :aliases ("Intel Thor" "Gateway 2000 Thor"))

(defpc "endeavor" "[i430FX] Intel Advanced/EV"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :sound :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :s3-trio64-onboard-pci
  :sound :sb-vibra16s-onboard
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "endeavor/1006cb0_.bio")))
  :aliases ("Intel Endeavor"))

(defpc "monaco" "[i430FX] Intel Advanced/MA"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :mach64ct-onboard
  :sound :cs4232-onboard
  :devices (:i430fx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x0B :video 1 2 3 4) (#x11 :normal 1 3 2 4) (#x13 :normal 2 1 3 4))
  :bios (("monaco" "Intel AMIBIOS - Revision 1.00.07.BU0" (:intel-inverted #x20000 "monaco/1007BU0_.BIO"))
         ("bravomst" "Intel AMIBIOS - Revision 1.00.12.BU0Q (AST Bravo MS-T)" (:intel-inverted #x20000 "monaco/1012BU0Q.BIO")))
  :aliases ("Intel Monaco" "AST Bravo MS-T"))

(defpc "ms5119" "[i430FX] MSI MS-5119"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:w837x7 :w83787f :w837x7-key-89) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2))
  :bios (("ms5119" "AMIBIOS 6 (071595) - Revision A37EB" (:linear #xE0000 #x20000 "ms5119/A37EB.ROM"))
         ("ms5119_451pg" "AwardBIOS v4.51PG - Release 2.3 (by Rainbow)" (:linear #xE0000 #x20000 "ms5119/MS-5120.BIN"))))

(defpc "pb640" "[i430FX] Packard Bell PB640"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :video :gd5440-onboard-pci
  :devices (:i430fx-rev02 :piix-rev02 (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x11 :normal 1 2 3 4) (#x13 :normal 2 1 3 4) (#x0B :normal 3 2 1 4) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x20000 "pb640/1007CP0R.BIO")))
  :aliases ("Packard Bell Thousand Oaks"))

(defpc "mb500n" "[i430FX] PC Partner MB500N"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #x4F0
  :devices (:nvr-at :i430fx :piix-no-mirq (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x11 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "mb500n/031396s.bin")))
  :aliases ("PC Partner P54CXD"))

(defpc "fmb" "[i430FX] QDI FMB"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-winchip :cpu-winchip2 :cpu-cx6x86 :cpu-cx6x86l :cpu-cx6x86mx)
  :chipset :intel-430fx :bus (:isa :isa16 :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:gameport :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x4F0
  :devices (:nvr-at :i430fx :piix-no-mirq (:w837x7 :w83787f :w837x7-key-89) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x14 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x12 :normal 3 4 2 1) (#x11 :normal 4 3 2 1))
  :bios (("fmb" "AMIBIOS 6 (071595) - Revision 1.83" (:linear #xE0000 #x20000 "fmb/P5IV183.ROM"))
         ("fmb_451pg" "AwardBIOS v4.51PG - 2001 Release (by Rainbow)" (:linear #xE0000 #x20000 "fmb/P5I437FM.BIN"))))

(defpc "sjptm" "[i430FX] Suk Jung SJ-PTM FX"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430fx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i430fx :piix (:um866x :um8663af) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :normal 2 3 4 1) (#x09 :normal 3 4 1 2) (#x0A :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "sjptm/p28f001bx-t-at-dip32-sj-pentium-fx-intel-p28f001bx-t-6a283cfb3cbff518008684.BIN")))
  :aliases ("Suk Jung SJ-PENTIUM FX"))

(defpc "acerv35n" "[i430HX] Acer V35N"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3450 3520) :multiplier (1.5 3.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 512
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430hx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-fr) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x0D :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "acerv35n/v35nd1s1.bin"))))

(defpc "ap53" "[i430HX] AOpen AP53"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3450 3520) :multiplier (1.5 2.5)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430hx :piix3 (:fdc37c669 #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x07 :southbridge) (#x06 :video 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "ap53/ap53r2c0.rom"))))

(defpc "8500tuc" "[i430HX] Biostar MB-8500TUC"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i430hx :piix3 (:um8669f #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x07 :southbridge 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "8500tuc/Tuc0221b.rom"))))

(defpc "d943" "[i430HX] Siemens-Nixdorf D943"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 512
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :video :gd5436-onboard-pci
  :sound :sb-vibra16c-onboard
  :devices (:nvr-at :i430hx :piix3 (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :video 4 0 0 0) (#x11 :normal 3 2 4 1) (#x12 :normal 2 1 3 4) (#x13 :normal 1 3 2 4))
  :spd (:spd-type-edo #x7 #x100)
  :bios (("d943" "PhoenixBIOS 4.05 - Revision 1.06.943" (:linear #xE0000 #x20000 "d943/d943_oct97.bin"))
         ("d943_oct96" "PhoenixBIOS 4.05 - Revision 1.02.943" (:linear #xE0000 #x20000 "d943/d943_oct96.bin"))
         ("d943_dec96" "PhoenixBIOS 4.05 - Revision 1.03.943" (:linear #xE0000 #x20000 "d943/d943_dec96.bin"))
         ("d943_sept97" "PhoenixBIOS 4.05 - Revision 1.05.943" (:linear #xE0000 #x20000 "d943/d943_sept97.bin")))
  :aliases ("Siemens Scenic 5H/___"))

(defpc "op47" "[i430HX] Siemens Simatic OP47"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 65536 4096) :nvram 512
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :devices (:i430hx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-normal :fdc37xxxx-370) (:i82091aa :i82091aa-26e) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x11 :normal 1 2 3 4) (#x14 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x12 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "op47/Op47bios.bin"))))

(defpc "gw2kma" "[i430VX] Gateway 2000 Mailman"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-cx6x86)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 512
  :flags (:gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :sb-vibra16c-onboard
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-fr) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge 0 0 0 4))
  :bios ((nil nil (:intel-inverted #x40000 "gw2kma/1007DQ0T.BIO" "gw2kma/1007DQ0T.RCV"))))

(defpc "rhino8" "[OPTi Viper] Octek Rhino 8"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 3.0)
  :chipset :opti-viper :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 131072 4096) :nvram 128
  :flags (:fdc :lpt-pri :uart-pri :uart-sec :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :opti55x (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x10 :normal 2 3 4 1) (#x11 :normal 3 4 1 2) (#x12 :normal 4 1 2 3) (#x14 :ide 4 0 0 0))
  :bios ((nil nil (:linear #xE0000 #x20000 "rhino8/R8V9704.BIN"))))

(defpc "5sbm2" "[SiS 5501] Chaintech 5SBM2"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :sis-5501 :bus (:isa :isa16 :pci)
  :ram (2048 131072 2048) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #x4F0
  :devices (:sis-550x (:um866x :um8663af) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x11 :normal 3 4 1 2))
  :bios (("5sbm2" "AwardBIOS v4.50PG - Revision 03/26/1996" (:linear #xE0000 #x20000 "5sbm2/5SBM0326.BIN"))
         ("5sbm2_v450gp" "AwardBIOS v4.50GP - Revision 07/17/1995" (:linear #xE0000 #x20000 "5sbm2/5SBM0717.BIN"))
         ("5sbm2_451pg" "AwardBIOS v4.51PG - Revision 2.2 (by Unicore Software)" (:linear #xE0000 #x20000 "5sbm2/2A5ICC3A.BIN")))
  :aliases ("Chaintech 5SBM" "Chaintech M103"))

(defpc "amis727" "[SiS 5511] AMI Atlas PCI-II"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :sis-5511 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x5200) :kbc-p1 #x44F0
  :devices (:sis-5511 (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge #xFE #xFF 0 0) (#x0A :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0C :normal 3 4 1 2) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "amis727/S727p.rom")))
  :aliases ("AMI S727"))

(defpc "ap5s" "[SiS 5511] AOpen AP5S"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :sis-5511 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (2048 524288 2048) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:sis-5511 (:fdc37c6xx :fdc37c665) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x11 :normal 3 4 1 2) (#x13 :normal 4 1 2 3))
  :bios (("ap5s" "AwardBIOS v4.51PG - Revision R1.60" (:linear #xE0000 #x20000 "ap5s/ap5s160.bin"))
         ("ap5s_450pg" "AwardBIOS v4.50PG - Revision R1.20" (:linear #xE0000 #x20000 "ap5s/ap5s120.bin"))
         ("ap5s_r150" "AwardBIOS v4.51PG - Revision R1.50" (:linear #xE0000 #x20000 "ap5s/AP5S150.BIN"))))

(defpc "fm562" "[SiS 5511] HP Pavilion 52xx"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 2.5) :not-cpu (:cpu-cx6x86 :cpu-cx6x86l :cpu-cx6x86mx)
  :chipset :sis-5511 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 524288 4096) :nvram 128
  :flags (:gameport :sound :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :sound :cs4232-onboard
  :devices (:sis-5511 (:fdc37c669 #x0) :intel-flash-bxt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :southbridge) (#x11 :normal 1 3 2 4) (#x13 :normal 2 1 3 4) (#x0B :video))
  :bios ((nil nil (:linear #xE0000 #x20000 "fm562/PR11_US.ROM")))
  :aliases ("HP Pavilion 53xx" "HP Pavilion 71xx (BCM FM562)" "HP Pavilion 72xx" "BCM FM562"))

(defpc "pc140_6260" "[SiS 5511] IBM PC 140 (type 6260)"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-winchip :cpu-winchip2 :cpu-cx6x86 :cpu-cx6x86l :cpu-cx6x86mx :cpu-pentiummmx)
  :chipset :sis-5511 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 4096) :nvram 128
  :flags (:video :apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :video :gd5436-onboard-pci
  :devices (:sis-5511 (:fdc37c669 #x0) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :southbridge) (#x0E :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x14 :video))
  :bios ((nil nil (:linear #xE0000 #x20000 "pc140_6260/LYKT32A.ROM"))))

(defpc "ms5124" "[SiS 5511] MSI MS-5124"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3380 3520) :multiplier (1.5 3.0)
  :chipset :sis-5511 :bus (:isa :isa16 :ps2-ports :pci)
  :ram (4096 524288 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:sis-5511 (:w837x7 :w83787f :w837x7-key-88) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge #xFE #xFF 0 0) (#x10 :normal 1 2 3 4) (#x11 :normal 4 1 2 3) (#x12 :normal 3 4 1 2) (#x0F :normal 2 3 4 1))
  :bios (("ms5124" "AMI WinBIOS (101094) - Revision AG77" (:linear #xE0000 #x20000 "ms5124/AG77.ROM"))
         ("ms5124_451pg" "AwardBIOS v4.51PG - Revision WG72P" (:linear #xE0000 #x20000 "ms5124/WG72P.BIN")))
  :aliases ("Premio 219E" "Premio 219F"))

(defpc "zeoswildcat" "[VLSI Wildcat] ZEOS Boa 2"
  :type :socket7-3v :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (3520 3520) :multiplier (1.5 2.5) :not-cpu (:cpu-cx6x86 :cpu-pentiummmx)
  :chipset :vlsi-wildcat :bus (:isa :isa16 :pci)
  :ram (4096 393216 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at) :kbc-p1 #x4F0
  :ide :ide-rz1001-pci
  :devices (:vl82c59x-wildcat :intel-flash-bxt (:fdc37c6xx :fdc37c665))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :ide 1 2 0 0) (#x0E :scsi 1 0 0 0) (#x0F :network 1 0 0 0) (#x11 :normal 1 2 3 4) (#x12 :normal 4 2 3 1) (#x13 :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "zeoswildcat/003606.BIN")))
  :aliases ("Zeos Pantera" "Zeos Wildcat"))

(defpc "m5ata" "[ALi ALADDiN IV+] Biostar M5ATA"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 4.5)
  :chipset :ali-aladdin-iv-plus :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1531 :ali1543)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x02 :southbridge 1 2 3 4) (#x0B :southbridge-ide 1 2 3 4) (#x0C :southbridge-pmu 1 2 3 4) (#x0F :southbridge-usb 1 2 3 4) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3))
  :spd (:spd-type-sdram #x3 #x40)
  :bios (("m5ata" "AwardBIOS v4.51PG - Revision 05/27/98" (:linear #xE0000 #x20000 "m5ata/ATA0527B.BIN"))
         ("m5ata_1223" "AwardBIOS v4.51PG - Revision 12/23/97" (:linear #xE0000 #x20000 "m5ata/ATA1223.BIN"))))

(defpc "ms5164" "[ALi ALADDiN IV+] MSI MS-5164"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 83333333) :millivolts (2100 3520) :multiplier (1.5 3.0)
  :chipset :ali-aladdin-iv-plus :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1531 :ali1543 :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x02 :southbridge 1 2 3 4) (#x0B :southbridge-ide 5 6 0 0) (#x0C :southbridge-pmu 1 2 3 4) (#x0F :southbridge-usb 1 2 3 4) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3) (#x07 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "ms5164/W564MS43.005"))))

(defpc "m560" "[ALi ALADDiN IV+] PC Chips M560"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 83333333) :millivolts (2100 3520) :multiplier (1.5 3.0)
  :chipset :ali-aladdin-iv-plus :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1531 :ali1543 :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x02 :southbridge 1 2 3 4) (#x0B :southbridge-ide 1 2 3 4) (#x0C :southbridge-pmu 1 2 3 4) (#x0F :southbridge-usb 1 2 3 4) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "m560/5600410s.ami"))))

(defpc "awp601" "[Cyrix MediaGX MMX] AEWIN AW-H602"
  :type :socket7 :cpu (:gxm)
  :clock (30000000 33333333) :millivolts (2800 3000) :multiplier (5.0 8.0)
  :chipset :cyrix-cx5530 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 8192) :nvram 512
  :flags (:video :sound :nic-pri :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :cyrix-gxm-video
  :sound :cs5530-xpressaudio
  :net :rtl8139c-plus-onboard
  :devices (:cyrix-gxm :cs5530 (:w83977 :w83977f :w83977-ami) (:w83977 :w83977ef :w83977-no-nvr) :sst-flash-29ee020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x12 :southbridge) (#x13 :southbridge-usb 1 0 0 0) (#x0D :network 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2))
  :bios ((nil nil (:linear #xC0000 #x40000 "awp601/P601-A1.BIN"))))

(defpc "p5gxm" "[Cyrix MediaGX MMX] ECS P5GX-M"
  :type :socket7 :cpu (:gxm)
  :clock (30000000 33333333) :millivolts (2800 3000) :multiplier (5.0 8.0)
  :chipset :cyrix-cx5530 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :cyrix-gxm-video
  :sound :cs5530-xpressaudio
  :devices (:cyrix-gxm :cs5530 (:pc97317 :pcx730x-15c :pcx730x-ami :pcx7307-pc97317) :sst-flash-29ee020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x12 :southbridge) (#x13 :southbridge-usb 1 0 0 0) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2))
  :bios ((nil nil (:linear #xC0000 #x40000 "p5gxm/p5gx-m.bin"))))

(defpc "msc655b" "[Cyrix MediaGX MMX] Maxan Systems MSC-655B"
  :type :socket7 :cpu (:gxm)
  :clock (30000000 33333333) :millivolts (2800 3000) :multiplier (5.0 8.0)
  :chipset :cyrix-cx5530 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :sound :nic-pri :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :cyrix-gxm-video
  :sound :cs5530-xpressaudio
  :net :rtl8139c-plus-onboard
  :devices (:cyrix-gxm :cs5530 (:pc97317 :pcx730x-02e :pcx730x-ami :pcx7307-pc97317) (:w83977 :w83977ef :w83977-no-nvr :w83977-secondary) :sst-flash-29ee020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x12 :southbridge) (#x13 :southbridge-usb 1 0 0 0) (#x0D :network 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "msc655b/msc-655b.bin"))))

(defpc "t3032" "[Cyrix MediaGX MMX] Tatung T3032"
  :type :socket7 :cpu (:gxm)
  :clock (30000000 33333333) :millivolts (2800 3000) :multiplier (5.0 8.0)
  :chipset :cyrix-cx5530 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (16384 262144 8192) :nvram 256
  :flags (:video :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :cyrix-gxm-video
  :sound :cs5530-xpressaudio
  :devices ((:cyrix-gxm :gxm-keep-memory-on-cpu-reset) :cs5530 (:pc97317 :pcx730x-02e :pcx730x-phoenix-42i :pcx7307-pc97317) :sst-flash-29ee020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x12 :southbridge) (#x13 :southbridge-usb 1 0 0 0) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x11 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "t3032/au000.rom")))
  :aliases ("Cyrix Unicorn"))

(defpc "acerm3a" "[i430HX] Acer M3A"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-cx6x86mx)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 512
  :flags (:gameport :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430hx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x0C :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0E :normal 3 4 1 2) (#x0F :normal 4 1 2 3) (#x10 :video 4 0 0 0))
  :bios ((nil nil (:linear #xE0000 #x20000 "acerm3a/r01-b3.bin")))
  :aliases ("Acer AcerPower Ultima"))

(defpc "54tdp" "[i430HX] AIR 54TDP"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :eisa :pci)
  :ram (2048 786432 2048) :nvram 128
  :flags (:apm :scsi)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :scsi :aic7880-pci
  :devices (:nvr-at :i430hx :pceb :esc :fdc37c669 :ioapic-ami :winbond-flash-w29c011a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :scsi 4 0 0 0) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "54tdp/54tdp103.rom")))
  :aliases ("Advanced Integration Research 54TDP"))

(defpc "p55t2p4" "[i430HX] ASUS P/I-P55T2P4"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 4.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430hx :piix3 (:w83877 :w83877f :w83877-3f0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "p55t2p4/0207_j2.bin"))))

(defpc "p65up5_cp55t2d" "[i430HX] ASUS P/I-P65UP5 (C-P55T2D)"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430hx :piix3-ioapic (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010 (:ioapic-validated-up :ioapic-params))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p65up5/TD5I0201.AWD"))))

(defpc "rubyusb" "[i430HX] HP Pavilion 73xx"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 4096) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :s3-virge-325-onboard-pci
  :sound :ymf701
  :devices (:i430hx :piix3 (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x40000 "rubyusb/1005DL0L.BIO" "rubyusb/1005DL0L.RCV")))
  :aliases ("HP Pavilion 74xx" "HP Ruby USB"))

(defpc "cu430hx" "[i430HX] Intel CU430HX"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 4096) :nvram 256
  :flags (:sound :nic-pri :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :sb-vibra16c-onboard
  :net :i82557b-onboard
  :devices (:i430hx :piix3 (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0C :network 4 0 0 0) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x07 :southbridge) (#x0A :normal 3 0 0 0))
  :bios (("cu430hx" "Intel AMIBIOS - Revision 1.00.06.DK0" (:intel-inverted #x40000 "cu430hx/1006DK0_.BIO" "cu430hx/1006DK0_.BI1"))
         ("equium5200" "Intel AMIBIOS - Revision 1.00.03.DK08 (Toshiba Equium 5xx0D)" (:intel-inverted #x40000 "cu430hx/1003DK08.BIO" "cu430hx/1003DK08.BI1"))
         ("powermatev2p2" "Intel AMIBIOS - Revision 1.00.04.DK0K (NEC PowerMate V2xxx/P2xxx)" (:intel-inverted #x40000 "cu430hx/1004DK0K.BIO" "cu430hx/1004DK0K.BI1")))
  :aliases ("Intel Cumberland" "Toshiba Equium 5xx0D" "NEC PowerMate V2xxx" "NEC PowerMate P2xxx"))

(defpc "tc430hx" "[i430HX] Intel TC430HX"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 4096) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :s3-virge-375-onboard-pci
  :sound :ymf701
  :devices (:i430hx :piix3 (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge))
  :bios (("tc430hx" "Intel AMIBIOS - Revision 1.00.07.DH0" (:intel-inverted #x40000 "tc430hx/1007DH0_.BIO" "tc430hx/1007DH0_.BI1"))
         ("millennialxa" "Intel AMIBIOS - Revision 1.00.02.DH05 (Micron Millennia LXA/ClientPro MTA)" (:intel-inverted #x40000 "tc430hx/1002DH05.BIO" "tc430hx/1002DH05.BI1"))
         ("infinia7200" "Intel AMIBIOS - Revision 1.00.08.DH08 (Toshiba Infinia 7xx1)" (:intel-inverted #x40000 "tc430hx/1008DH08.BIO" "tc430hx/1008DH08.BI1")))
  :aliases ("Intel Tucson" "Micron ClientPro MTA" "Micron Millennia LXA" "Toshiba Infinia 7xx1"))

(defpc "m7shi" "[i430HX] Micronics M7S-Hi"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 512
  :flags (:gameport :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430hx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x07 :southbridge) (#x12 :normal 4 1 2 3) (#x11 :normal 3 4 1 2) (#x10 :normal 2 3 4 1) (#x0F :normal 1 2 3 4) (#x00 :northbridge))
  :bios (("m7shi" "PhoenixBIOS 4.0 Release 6.0 - Revision 01/21/98" (:linear #xC0000 #x40000 "m7shi/M7ns04.rom"))
         ("m7shi_97" "PhoenixBIOS 4.0 Release 6.0 - Revision 05/20/97" (:linear #xC0000 #x40000 "m7shi/m7shi2n.rom"))))

(defpc "epc2102" "[i430HX] RadiSys EPC-2102"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 128
  :flags (:ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x5200) :kbc-p1 #x44F0
  :devices (:nvr-at :i430hx :piix3 (:i82091aa :i82091aa-022) :radisys-config :sst-flash-39sf010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 4 1 2 3) (#x0F :normal 3 4 1 2) (#x10 :normal 2 3 4 1) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "epc2102/P5000HX.ROM"))))

(defpc "pcv90" "[i430HX] Sony Vaio PCV-90"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 4096) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :mach64gt-onboard
  :sound :ymf701
  :devices (:i430hx :piix3 (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x40000 "pcv90/1010DD04.BIO" "pcv90/1010DD04.RCV")))
  :aliases ("Sony Vaio PCV-70" "Sony Vaio PCV-100" "Sony Vaio PCV-120" "Intel Agate" "Intel AG430HX"))

(defpc "p55t2s" "[i430HX] Supermicro P55T2S"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.0)
  :chipset :intel-430hx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 524288 4096) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i430hx :piix3 (:pc87306 :pcx730x-ami) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x12 :normal 1 2 3 4) (#x13 :normal 4 1 2 3) (#x14 :normal 3 4 1 2) (#x11 :normal 2 3 4 1) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "p55t2s/s6y08t.rom"))))

(defpc "ap5vm" "[i430VX] AOpen AP5VM"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2600 3520) :multiplier (1.5 3.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :scsi :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :scsi :ncr53c810-onboard-pci
  :devices (:nvr-at :i430vx :piix3 (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x06 :scsi 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "ap5vm/AP5V270.ROM"))))

(defpc "p55tvp4" "[i430VX] ASUS P/I-P55TVP4"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:w83877 :w83877f :w83877-3f0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "p55tvp4/0204_128.BIN"))))

(defpc "5ivg" "[i430VX] Azza PT-5IV"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:gm82c803c #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "5ivg/5IVG.BIN"))))

(defpc "pb810" "[i430VX] BCM FM530"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 83333333) :millivolts (2500 3520) :multiplier (1.5 4.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 512
  :flags (:video :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :s3-trio64v2dx-onboard-pci
  :sound :cs4237b
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal :fdc37xxxx-370) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x13 :normal 2 1 3 4) (#x11 :normal 1 3 2 4) (#x0B :video 1 2 3 4) (#x07 :southbridge))
  :bios (("pb810" "AwardBIOS v4.51PG - Revision 1.25I (Packard Bell PB810)" (:linear #xE0000 #x20000 "pb810/G400125I.BIN"))
         ("pb810_ast300" "AwardBIOS v4.51PG - Revision 3.00 (AST Bravo EL)" (:linear #xE0000 #x20000 "pb810/JEWEL.BIN"))
         ("pb810_ast" "AwardBIOS v4.51PG - Revision 3.03 (AST Bravo EL)" (:linear #xE0000 #x20000 "pb810/2a59gjew.bin")))
  :aliases ("AST 221630-xxx" "AST Bravo EL" "Packard Bell PB810" "Packard Bell PB820"))

(defpc "8500tvxa" "[i430VX] Biostar MB-8500TVX-A"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2600 3520) :multiplier (1.5 3.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:um8669f #x0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 2 1) (#x0B :normal 4 3 2 1))
  :bios ((nil nil (:linear #xE0000 #x20000 "8500tvxa/tvx0619b.rom"))))

(defpc "presario2240" "[i430VX] Compaq Presario 224x"
  :type :socket7 :cpu (:socket5-7)
  :clock (66666667 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (16384 65536 4096) :nvram 512
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :s3-trio64v2dx-onboard-pci
  :sound :ess-1888-compaq
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-normal) :sst-flash-29ee020)
  :pci-config :type-1flag-no-bridges
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x14 :video 3 0 0 0) (#x13 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "presario2240/B0184008.ROM")))
  :aliases ("MiTAC/Trigon TITAN-M"))

(defpc "presario4500" "[i430VX] Compaq Presario 45xx"
  :type :socket7 :cpu (:socket5-7)
  :clock (66666667 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (16384 65536 4096) :nvram 512
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :s3-trio64v2dx-onboard-pci
  :sound :ess-1887
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx1 :fdc37c93x-apm) :sst-flash-29ee020)
  :pci-config :type-1flag-no-bridges
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x14 :video 3 0 0 0) (#x13 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "presario4500/B013300I.ROM")))
  :aliases ("MiTAC/Trigon SNIPER" "MiTAC/Trigon TITAN-R"))

(defpc "dellhannibalp" "[i430VX] Dell Dimension XPS Pxxxa/Mxxxa"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 512
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-fr) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge 0 0 0 4))
  :bios ((nil nil (:intel-inverted #x40000 "dellhannibalp/1003DY0J.BIO" "dellhannibalp/1003DY0J.RCV")))
  :aliases ("Intel Hannibal+"))

(defpc "p5vxb" "[i430VX] ECS P5VX-B"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x05 :normal 1 2 3 4) (#x06 :normal 2 3 4 1) (#x08 :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x07 :southbridge 0 0 0 4))
  :bios (("p5vxb" "AwardBIOS v4.50PG - Revision 1.0" (:linear #xE0000 #x20000 "p5vxb/P5VXB10.BIN"))
         ("p5vxb_451pg" "AwardBIOS v4.51PG - Revision 1.5c" (:linear #xE0000 #x20000 "p5vxb/P5VXB15C.BIN"))))

(defpc "p55va" "[i430VX] Epox P55-VA"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 512
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-fr) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "p55va/va021297.bin"))))

(defpc "gw2kte" "[i430VX] Gateway 2000 Hitman"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2200 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 512
  :flags (:gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :sb-vibra16c-onboard
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-fr) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge 0 0 0 4))
  :bios ((nil nil (:intel-inverted #x40000 "gw2kte/1008CY1T.BIO" "gw2kte/1008CY1T.RCV")))
  :aliases ("Intel Tiger Eye" "Intel TE430VX"))

(defpc "brio80xx" "[i430VX] HP Brio 80xx"
  :type :socket7 :cpu (:socket5-7)
  :clock (66666667 66666667) :millivolts (2200 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 512
  :flags (:video :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :s3-trio64v2dx-onboard-pci
  :devices (:i430vx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal :fdc37xxxx-370) :sst-flash-29ee020)
  :pci-config :type-1
  :pci-slots ((#x07 :southbridge) (#x14 :video 4 0 0 0) (#x13 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x11 :normal 3 4 1 2) (#x00 :northbridge))
  :bios ((nil nil (:linear #xC0000 #x40000 "brio80xx/Hf0705.rom"))))

(defpc "ergoe452" "[i430VX] ICL ErgoPro e452/e652"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2200 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430vx :piix3 (:pc87307 :pcx7307-pc87307 :pcx7307-rtc :fdc-flag-ignore-densel-force) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x06 :normal 2 3 4 1) (#x07 :normal 3 4 1 2) (#x08 :normal 4 1 2 3) (#x0D :video 4 0 0 0) (#x0C :southbridge 0 0 0 4))
  :bios (("ergoe452" "ICL BIOS #58 - Revision 1.28" (:linear #xE0000 #x20000 "ergoe452/B58_G.LDB"))
         ("ergoe452_111" "ICL BIOS #58 - Revision 1.11" (:linear #xE0000 #x20000 "ergoe452/e452.bin"))
         ("ergoe452_121" "ICL BIOS #58 - Revision 1.21" (:linear #xE0000 #x20000 "ergoe452/B58_c.ldb")))
  :aliases ("Fujitsu ErgoPro e452/e652" "MikroMikko ErgoPro e452/e652"))

(defpc "lgibmx52" "[i430VX] LG IBM Multinet x52"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 4.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:w83877 :w83877f :w83877-3f0) :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x07 :southbridge))
  :bios (("lgibmx52" "PhoenixBIOS 4.05 - Revision 03/26/99" (:linear #xE0000 #x20000 "lgibmx52/MS5136 LG IBM OEM.ROM"))
         ("lgibmx52_082197" "PhoenixBIOS 4.05 - Revision 08/21/97" (:linear #xE0000 #x20000 "lgibmx52/BIOS.ROM")))
  :aliases ("MSI MS-5136"))

(defpc "pb680" "[i430VX] Packard Bell PB68x"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.0) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 131072 4096) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :s3-trio64vplus-onboard-pci
  :devices (:i430vx :piix3 (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 4 0 0 0) (#x11 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x07 :southbridge))
  :bios ((nil nil (:intel-inverted #x40000 "pb680/1012DN0R.BIO" "pb680/1012DN0R.RCV")))
  :aliases ("Packard Bell Orlando" "Packard Bell 2D" "Packard Bell 3D" "Packard Bell MMX" "Packard Bell R501" "Intel NV430VX" "Intel Orlando" "Intel Tampa"))

(defpc "mb520n" "[i430VX] PC Partner MB520N"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2600 3520) :multiplier (1.5 3.5)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:fdc37c669 #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x11 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "mb520n/520n503s.rom")))
  :aliases ("Aristo AM-43xVX" "Shi-Tec Royal II"))

(defpc "430vx" "[i430VX] Shuttle HOT-557"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :intel-430vx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 131072 4096) :nvram 128
  :flags (:gameport :apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i430vx :piix3 (:um8669f #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x11 :normal 2 3 4 1) (#x12 :normal 1 2 3 4) (#x14 :normal 3 4 1 2) (#x13 :normal 4 1 2 3) (#x07 :southbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "430vx/55XWUQ0E.BIN")))
  :aliases ("Award 430VX PCI"))

(defpc "nupro592" "[i430TX] ADLink NuPRO-59x"
  :type :socket7 :cpu (:socket5-7)
  :clock (66666667 66666667) :millivolts (1900 2800) :multiplier (1.5 5.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :nic-pri :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :chips-69000-onboard
  :net :i82559c-onboard
  :devices (:i430tx :piix4 (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :intel-flash-bxt :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0B :video 3 4 1 2) (#x0C :network 4 1 2 3) (#x11 :normal 1 2 3 4) (#x12 :normal 4 1 2 3) (#x13 :normal 3 4 1 2) (#x14 :normal 2 3 4 1) (#x07 :southbridge 0 0 0 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xC0000 #x40000 "nupro592/np590b10.bin")))
  :aliases ("ADLink NuPRO-590" "ADLink NuPRO-591" "ADLink NuPRO-592"))

(defpc "tx97" "[i430TX] ASUS TX97"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :devices (:i430tx :piix4 (:w83877 :w83877tf :w83877-3f0) :intel-flash-bxt :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x01 :southbridge 1 2 3 4) (#x0D :normal 1 2 3 4) (#x08 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "tx97/0112.001"))))

(defpc "txp4x" "[i430TX] ASUS TXP4-X"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2100 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:sound :apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :sound :sb-vibra16cl-onboard
  :devices (:i430tx :piix4 (:w83877 :w83877f :w83877-3f0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x01 :southbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios (("txp4x" "AwardBIOS v4.51PG - Revision 0112el-1 (Patched)" (:linear #xE0000 #x20000 "txp4x/0112ELJ2.BIN"))
         ("txp4x_aw0108" "AwardBIOS v4.51PG - Revision 0108el" (:linear #xE0000 #x20000 "txp4x/XE5L0108.AWD"))
         ("txp4x_mr346" "MR BIOS V3.46 - Revision V09BB5WB" (:linear #xE0000 #x20000 "txp4x/v09bb5wb.bin"))))

(defpc "awardeval" "[i430TX] AwardBIOS v6.00PG Beta Evaluation Board"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2700 3520) :multiplier (1.5 3.0)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:i430tx :piix4 (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x01 :southbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios (("awardeval" "AwardBIOS v4.51PG (v6.00PG Beta) - Revision 01/11/98" (:linear #xE0000 #x20000 "awardeval/test.bin"))
         ("awardeval_112197" "AwardBIOS v4.51PG (v6.00PG Beta) - Revision 11/21/97" (:linear #xE0000 #x20000 "awardeval/2a59ie39.bin"))))

(defpc "optiplexgn" "[i430TX] Dell OptiPlex GN+"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :s3-trio64v2dx-onboard-pci
  :sound :sb-vibra16xv-onboard
  :devices (:i430tx :piix4 :dec21152 (:pc87307 :pcx730x-phoenix-42 :pcx7307-pc87307) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x0E :normal 3 4 2 1) (#x0D :normal 2 1 3 4) (#x10 :video 4 0 0 0) (#x11 :network 4 0 0 0) (#x07 :southbridge 0 0 0 4) (#x0F :bridge) (#x09 :normal 1 2 3 4) (#x0A :normal 4 2 1 3) (#x0B :normal 1 3 4 2))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xC0000 #x40000 "optiplexgn/DELL.ROM")))
  :aliases ("Dell System Thredbo"))

(defpc "tomahawk" "[i430TX] Gateway E-1000"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2100 3520) :multiplier (1.5 5.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :sound :nic-pri :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :s3-trio64v2dx-onboard-pci
  :sound :cs4236b-onboard
  :net :pcnet-am79c973-onboard
  :devices (:i430tx :piix4 (:fdc37c67x :fdc37xxx2 :fdc37xxxx-370) :amd-flash-29f020a :lm78 :lm75-1-4a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0F :southbridge 1 2 3 4) (#x0D :video 3 0 0 0) (#x0E :network 4 0 0 0) (#x06 :normal 1 2 3 4) (#x07 :normal 2 3 4 1) (#x08 :normal 3 4 1 2))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xC0000 #x40000 "tomahawk/0AAGT046.ROM")))
  :aliases ("Gateway Tomahawk" "Anigma SCI Pentium LPX"))

(defpc "tx97xv" "[i430TX] HP Pavilion 81xx"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4600) :kbc-p1 #xCF0
  :video :mach64vt3-onboard
  :devices (:i430tx :piix4 (:pc87307 :pcx730x-ami :pcx7307-pc87307 :pcx730x-15c) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :video 1 0 0 0))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xC0000 #x40000 "tx97xv/Bios.rom")))
  :aliases ("ASUS TX97-XV" "HP Arnold3"))

(defpc "an430tx" "[i430TX] Intel AN430TX"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :mach64gtb-onboard
  :sound :ymf715-onboard
  :devices (:i430tx :piix4 (:pc87307 :pcx730x-phoenix-42i :pcx7307-pc97307) (:pc87307 :pcx730x-ami :pcx7307-pc97307) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 0 4) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x08 :video 4 0 0 0))
  :spd (:spd-type-sdram #x3 #x80)
  :bios (("an430tx" "PhoenixBIOS 4.0 Release 6.0 - Revision P10-0095" (:intel-inverted #x40000 "an430tx/P10-0095.BIO" "an430tx/P10-0095.BI1"))
         ("pcv150" "PhoenixBIOS 4.0 Release 6.0 - Revision P02-0011 (Sony Vaio PCV-130/150)" (:intel-inverted #x40000 "an430tx/P02-0011.BIO" "an430tx/P02-0011.BI1"))
         ("millenniamme" "PhoenixBIOS 4.0 Release 6.0 - Revision P07-0024 (Micron Millennia MME)" (:intel-inverted #x40000 "an430tx/P07-0024.BIO" "an430tx/P07-0024.BI1"))
         ("pb79x" "PhoenixBIOS 4.0 Release 6.0 - Revision P09-0006 (Packard Bell PB79x)" (:intel-inverted #x40000 "an430tx/ANP0911A.BIO" "an430tx/ANP0911A.BI1")))
  :aliases ("Intel Anchorage" "Micron Millennia MME" "Packard Bell PB79x" "Sony Vaio PCV-130" "Sony Vaio PCV-150"))

(defpc "ym430tx" "[i430TX] Intel YM430TX"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2800 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-k5 :cpu-5k86 :cpu-k6 :cpu-k6-2 :cpu-k6-2c :cpu-k6-3 :cpu-k6-2p)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430tx :piix4 (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x01 :southbridge 1 2 3 4) (#x0D :normal 1 2 3 4) (#x08 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "ym430tx/YM430TX.003")))
  :aliases ("Intel Yamamoto" "Intel TXP4"))

(defpc "thunderbolt" "[i430TX] Micronics Thunderbolt"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2500 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-winchip :cpu-winchip2)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :ymf701
  :devices (:i430tx :piix4 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal :fdc37c93x-no-nvr) :intel-flash-bxt :lm78)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 1 2 3) (#x11 :normal 0 1 2 3) (#x12 :normal 1 2 3 0) (#x13 :normal 2 3 0 1) (#x14 :normal 3 0 1 2))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xC0000 #x40000 "thunderbolt/tbolt-01.rom"))))

(defpc "ms5156" "[i430TX] MSI MS-5156"
  :type :socket7 :cpu (:socket5-7)
  :clock (55000000 75000000) :millivolts (2700 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430tx (:piix4 :piix4-nvr-ami-1995) (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x11 :normal 1 2 3 4) (#x07 :southbridge 0 0 0 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios (("ms5156w" "AwardBIOS v4.51PG - Revision 1.5" (:linear #xE0000 #x20000 "ms5156/W556MS15.BIN"))
         ("ms5156a" "AMIBIOS 6 (071595) - Revision 1.0" (:linear #xE0000 #x20000 "ms5156/A556MS10.ROM"))
         ("ms5156aj" "AMIBIOS 6 (071595) - Revision 1.0 (Japanese)" (:linear #xE0000 #x20000 "ms5156/A556J110.ROM"))
         ("ms5156atc" "AMIBIOS 6 (071595) - Revision 1.0 (Traditional Chinese)" (:linear #xE0000 #x20000 "ms5156/A556C410.ROM"))
         ("ms5156asc" "AMIBIOS 6 (071595) - Revision 1.3 (Simplified Chinese)" (:linear #xE0000 #x20000 "ms5156/A556C313.ROM"))
         ("ms5156wab" "AwardBIOS v4.51PG - Revision 1.6B1 (ACPI Beta)" (:linear #xE0000 #x20000 "ms5156/W556MS16.001"))))

(defpc "ma23c" "[i430TX] NEC Mate NX MA23C"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2700 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-cx6x86 :cpu-cx6x86l :cpu-cx6x86mx)
  :chipset :intel-430tx :bus (:ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :ymf715-onboard
  :devices (:i430tx :piix4 :nec-mate-unk (:fdc37c67x :fdc37xxx5 :fdc37xxxx-370) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x0B :video 3 4 1 2))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ma23c/BIOS.ROM"))))

(defpc "mb540n" "[i430TX] PC Partner MB540N"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2700 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:i430tx :piix4 (:um8669f #x0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :normal 1 2 3 4) (#x13 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x11 :normal 4 1 2 3) (#x07 :southbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "mb540n/Tx0720ug.bin")))
  :aliases ("Aristo AM-430TX"))

(defpc "56a5" "[i430TX] Soltek SL-56A5"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2800 3520) :multiplier (1.5 5.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:i430tx :piix4 (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x07 :southbridge 1 2 3 4) (#x10 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "56a5/54p5b6b.bin")))
  :aliases ("Soltek SL-56A2"))

(defpc "p5mms98" "[i430TX] Supermicro P5MMS98"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 3.5) :not-cpu (:cpu-cx6x86mx)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (4096 262144 4096) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430tx :piix4 (:w83977 :w83977f :w83977-ami :w83977-no-nvr) :intel-flash-bxt :lm78 :lm75-1-4a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "p5mms98/s981182.rom"))))

(defpc "richmond" "[i430TX] TriGem RD535"
  :type :socket7 :cpu (:socket5-7)
  :clock (60000000 66666667) :millivolts (2100 3520) :multiplier (1.5 3.5)
  :chipset :intel-430tx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i430tx :piix4 :it8671f :intel-flash-bxt :lm78 :lm75-1-4a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "richmond/RICHMOND.ROM")))
  :aliases ("TriGem Richmond"))

(defpc "cb52xsi" "[SiS 5571] Daewoo CD520"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2800 3520) :multiplier (1.5 3.0)
  :chipset :sis-5571 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5571 (:fdc37c669 :fdc37c6xx-370) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge 1 2 3 4) (#x0D :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x07 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "cb52xsi/CD5205S.ROM")))
  :aliases ("Daewoo CB52X-SI" "Daewoo CD525" "Daewoo CT501" "Daewoo CT520"))

(defpc "ms5146" "[SiS 5571] MSI MS-5146"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2800 3520) :multiplier (1.5 3.0)
  :chipset :sis-5571 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 262144 8192) :nvram 256
  :flags (:gameport :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5571 (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge 1 2 3 4) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3))
  :bios (("ms5146" "AMIBIOS 6 (071595) - Revision 1.1" (:linear #xE0000 #x20000 "ms5146/A546MS11.ROM"))
         ("ms5146_451pg" "AwardBIOS v4.51PG - Revision 2.1" (:linear #xE0000 #x20000 "ms5146/W546MS21.BIN"))))

(defpc "r534f" "[SiS 5571] Rise R534F"
  :type :socket7 :cpu (:socket5-7)
  :clock (55000000 83333333) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :sis-5571 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 393216 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5571 (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge 1 2 3 4) (#x0B :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x11 :normal 4 1 2 3))
  :bios (("r534f_1998" "AwardBIOS v4.51PG - Revision 06/12/1998" (:linear #xE0000 #x20000 "r534f/r534f008-1998.bin"))
         ("r534f" "AwardBIOS v4.51PG - Revision 03/13/2000 (by Unicore Software)" (:linear #xE0000 #x20000 "r534f/r534f008.bin"))))

(defpc "sp97xv" "[SiS 5581] ASUS SP97-XV"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :sis-5581 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5581 (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x13 :video 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "sp97xv/0109XVJ2.BIN"))))

(defpc "sq578" "[SiS 5581] BCM SQ-578"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :sis-5581 :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5581 (:w83877 :w83877tf :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0D :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x09 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "sq578/578b03.rom"))))

(defpc "ms5172" "[SiS 5591] MSI MS-5172"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2500 3520) :multiplier (1.5 3.0)
  :chipset :sis-5591 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5591-1997 (:w83877 :w83877tf :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :agpbridge) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2))
  :bios ((nil nil (:linear #xE0000 #x20000 "ms5172/A572MS15.ROM"))))

(defpc "m558" "[Utron UT85C50x] PC Chips M558"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 3.0)
  :chipset :utron-ut85c50x :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 262144 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices (:nvr-at :ut85c50x (:um866x :um8663bf) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x05 :northbridge) (#x08 :normal 2 3 4 1) (#x09 :normal 3 4 1 2) (#x0A :normal 4 1 2 3) (#x0B :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "m558/5581108S.ROM"))))

(defpc "ficva502" "[VIA VPX] FIC VA-502"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2800 3520) :multiplier (1.5 3.0)
  :chipset :via-apollo-vpx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-vpx :via-vt82c586b (:fdc37c669 :fdc37c6xx-370) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x07 :southbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "ficva502/VA502bp.BIN"))))

(defpc "ficpa2012" "[VIA VP3] FIC PA-2012"
  :type :socket7 :cpu (:socket5-7)
  :clock (55000000 75000000) :millivolts (2100 3520) :multiplier (1.5 5.5)
  :chipset :via-apollo-vp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-vp3 :via-vt82c586b (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xE0000 #x20000 "ficpa2012/113jb16.awd"))))

(defpc "5avp3" "[VIA VP3] Lucky Star 5AVP3"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 5.5)
  :chipset :via-apollo-vp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-vp3 :via-vt82c586b :it8661f :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xE0000 #x20000 "5avp3/lea7-3.bin"))))

(defpc "via809ds" "[VIA VP3] PC Partner VIA809DS"
  :type :socket7 :cpu (:socket5-7)
  :clock (50000000 75000000) :millivolts (2100 3520) :multiplier (1.5 5.5)
  :chipset :via-apollo-vp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-vp3 :via-vt82c586b (:fdc37c669 #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xE0000 #x20000 "via809ds/v30422sg.rom"))))

(defpc "p5a" "[ALi ALADDiN V] ASUS P5A"
  :type :sockets7 :cpu (:socket5-7)
  :clock (60000000 120000000) :millivolts (2000 3520) :multiplier (1.5 5.5)
  :chipset :ali-aladdin-v :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :ess-solo1-onboard
  :devices (:ali1541 :ali1543c :sst-flash-39sf020 :w83781d-p5a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x09 :normal 4 1 2 3) (#x0D :normal 4 1 2 3) (#x06 :sound 3 4 1 2))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xC0000 #x40000 "p5a/1011.005"))))

(defpc "cobalt3k_carmel" "[ALi ALADDiN V] Cobalt Qube 3"
  :type :sockets7 :cpu (:socket5-7)
  :clock (100000000 100000000) :millivolts (2000 2800) :multiplier (3.0 4.5)
  :chipset :ali-aladdin-v :bus (:pci :usb :agp)
  :ram (32768 524288 8192) :nvram 256
  :flags (:video :video-only :keyboard :nic-pri :nic-sec :agp-internal :ide-pri :ide-sec :scsi :usb)
  :kbc-p1 #x0 :gpio-acpi #xFFFFFF00
  :net :dp83815-onboard
  :scsi :ncr53c875-onboard-pci
  :devices (:ali1541 :ali1543c :intel-flash-e28f0xx-cobalt3k :lm77-0-48 (:hd44780-cobalt3k :model->device->local))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x0E :scsi 4 1 2 3) (#x10 :network 3 4 1 2) (#x12 :network 2 3 4 1) (#x14 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("cobalt3k" "2.3.39" (:linear #x00000 #x100000 "cobalt3k/2.3.39.rom"))
         ("cobalt3k_2102" "2.10.2" (:linear #x00000 #x100000 "cobalt3k/cobalt-2.10.2-1M.rom"))
         ("cobalt3k_2103ext3" "2.10.3-ext3" (:linear #x00000 #x100000 "cobalt3k/cobalt-2.10.3-ext3-1M.rom"))
         ("cobalt3k_2103xfs" "2.10.3-xfs" (:linear #x00000 #x100000 "cobalt3k/cobalt-2.10.3-xfs-1M.rom")))
  :aliases ("Cobalt 4xxxWG" "Cobalt Carmel"))

(defpc "cobalt3k_pacifica" "[ALi ALADDiN V] Cobalt RaQ 3/4"
  :type :sockets7 :cpu (:socket5-7)
  :clock (100000000 100000000) :millivolts (2000 2800) :multiplier (3.0 4.5)
  :chipset :ali-aladdin-v :bus (:pci :usb :agp)
  :ram (32768 524288 8192) :nvram 256
  :flags (:video :video-only :keyboard :nic-pri :nic-sec :agp-internal :ide-pri :ide-sec :scsi :usb)
  :kbc-p1 #x0 :gpio-acpi #xFFFFFF20
  :net :i82559er-onboard
  :scsi :ncr53c875-onboard-pci
  :devices (:ali1541 :ali1543c :intel-flash-e28f0xx-cobalt3k :lm77-0-48 (:hd44780-cobalt3k :model->device->local))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x0E :scsi 4 1 2 3) (#x10 :network 3 4 1 2) (#x12 :network 2 3 4 1) (#x14 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("cobalt3k" "2.3.39" (:linear #x00000 #x100000 "cobalt3k/2.3.39.rom"))
         ("cobalt3k_2102" "2.10.2" (:linear #x00000 #x100000 "cobalt3k/cobalt-2.10.2-1M.rom"))
         ("cobalt3k_2103ext3" "2.10.3-ext3" (:linear #x00000 #x100000 "cobalt3k/cobalt-2.10.3-ext3-1M.rom"))
         ("cobalt3k_2103xfs" "2.10.3-xfs" (:linear #x00000 #x100000 "cobalt3k/cobalt-2.10.3-xfs-1M.rom")))
  :aliases ("Cobalt 3xxxR" "Cobalt Pacifica"))

(defpc "gwlucas" "[ALi ALADDiN V] Gateway Lucas"
  :type :sockets7 :cpu (:socket5-7)
  :clock (60000000 100000000) :millivolts (1300 3520) :multiplier (1.5 5.5)
  :chipset :ali-aladdin-v :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :gameport :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :es1373-onboard
  :devices (:ali1541 :ali1543c :sst-flash-39sf020 :cs4297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0E :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x0F :sound 1 2 3 4) (#x14 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x10 :normal 4 1 2 3))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xC0000 #x40000 "gwlucas/gw2kboot.rom")))
  :aliases ("MSI MS-5185" "Gateway ATX Select 366" "Gateway ATX Select 400"))

(defpc "5aa" "[ALi ALADDiN V] Gigabyte GA-5AA"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 140000000) :millivolts (1300 3520) :multiplier (1.5 5.5)
  :chipset :ali-aladdin-v :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1541 :ali1543c :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xE0000 #x20000 "5aa/GA-5AA.F7b"))))

(defpc "5ax" "[ALi ALADDiN V] Gigabyte GA-5AX"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 140000000) :millivolts (1300 3520) :multiplier (1.5 5.5)
  :chipset :ali-aladdin-v :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1541 :ali1543c :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios (("5ax" "AwardBIOS v4.51PG - Revision F4" (:linear #xE0000 #x20000 "5ax/5AX.F4"))
         ("5ax_600pg" "AwardBIOS v6.00PG - Release 4.1 (by eSupport)" (:linear #xE0000 #x20000 "5ax/6Z5KKG09.bin"))))

(defpc "ms5169" "[ALi ALADDiN V] MSI MS-5169"
  :type :sockets7 :cpu (:socket5-7)
  :clock (60000000 100000000) :millivolts (1300 3520) :multiplier (1.5 5.5) :not-cpu (:cpu-cx6x86mx)
  :chipset :ali-aladdin-v :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1541 :ali1543c :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x0E :normal 4 1 2 3) (#x10 :normal 3 4 1 2) (#x12 :normal 2 3 4 1) (#x14 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios (("ms5169" "AMIBIOS 6 (071595) - Revision 3.8 B3 (Beta)" (:linear #xE0000 #x20000 "ms5169/5169.rom"))
         ("ms5169v11" "AMIBIOS 6 (071595) - Revision 1.1 (Simplified Chinese)" (:linear #xE0000 #x20000 "ms5169/A569C311.ROM"))
         ("ms5169v14" "AMIBIOS 6 (071595) - Revision 1.4" (:linear #xE0000 #x20000 "ms5169/A569MS14.ROM"))
         ("ms5169v21" "AMIBIOS 6 (071595) - Revision 2.1" (:linear #xE0000 #x20000 "ms5169/A569MS21.ROM"))
         ("ms5169v27" "AMIBIOS 6 (071595) - Revision 2.7" (:linear #xE0000 #x20000 "ms5169/A569MS27.ROM"))
         ("ms5169v31" "AMIBIOS 6 (051499) - Revision 3.1" (:linear #xE0000 #x20000 "ms5169/A569MS31.ROM"))
         ("ms5169v37" "AMIBIOS 6 (071599) - Revision 3.7" (:linear #xE0000 #x20000 "ms5169/a5169ams.370"))))

(defpc "m579" "[ALi ALADDiN V] PC Chips M579"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 100000000) :millivolts (2000 3520) :multiplier (1.5 5.5)
  :chipset :ali-aladdin-v :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1541 :ali1543c :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x10 :normal 3 4 1 2) (#x12 :normal 2 3 4 1) (#x14 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xE0000 #x20000 "m579/MS6260S_Socket7_ALi_M1542_AMI.BIN")))
  :aliases ("Matsonic MS-6260S"))

(defpc "in530" "[SiS 530] BCM IN530"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 100000000) :millivolts (1800 3520) :multiplier (1.5 6.0)
  :chipset :sis-530 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0 :gpio-acpi #x3FFFF
  :video :sis6306-onboard
  :sound :ess-solo1-onboard
  :devices (:sis-530 (:w83877 :w83877tf :w83877-3f0 & ~0x04) :amd-flash-29f002nbt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :agpbridge) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :sound 4 1 2 3))
  :spd (:spd-type-sdram #x3 #x200)
  :bios (("in530_pb_129" "AMIBIOS 6 (071595) - Revision 1.29 (Various)" (:linear #xC0000 #x40000 "in530/52000129.rom"))
         ("in530_pb_111j" "AMIBIOS 6 (071595) - Revision 1.11J (Various)" (:linear #xC0000 #x40000 "in530/88200111.rom"))
         ("in530_mono_128" "AMIBIOS 6 (071595) - Revision 1.28 (Monorail)" (:linear #xC0000 #x40000 "in530/20888128.ROM"))
         ("in530_nec_136j" "AMIBIOS 6 (071595) - Revision 1.36J (NEC)" (:linear #xC0000 #x40000 "in530/0136J.ROM")))
  :aliases ("GVC FR520" "Packard Bell Miami" "NEC Valuestar U VU47L" "Packard Bell PB980"))

(defpc "compaqms" "[SiS 530] Compaq Mustang-S"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 100000000) :millivolts (1300 3500) :multiplier (1.5 6.0)
  :chipset :sis-530 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :sis6306-onboard
  :sound :ess-solo1-onboard
  :devices (:sis-530 :it8661f :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :southbridge) (#x02 :agpbridge) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :sound 4 1 2 3))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xC0000 #x40000 "compaqms/CARS6U20.EB9.BIN")))
  :aliases ("AZTech 27-M14" "Compaq 120694-101" "Compaq 387640-101" "Compaq Presario 5330" "Compaq Presario 5340"))

(defpc "5smm" "[SiS 530] Gigabyte GA-5SMM"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 100000000) :millivolts (1800 3520) :multiplier (1.5 5.5)
  :chipset :sis-530 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :sis6306-onboard
  :sound :ess-solo1-onboard
  :devices (:sis-530 :it8661f :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :agpbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0D :normal 3 4 1 2) (#x0F :sound 4 1 2 3))
  :spd (:spd-type-sdram #x3 #x200)
  :bios (("5smm" "AwardBIOS v4.51PG - Revision F5" (:linear #xC0000 #x40000 "5smm/5SMM.F5"))
         ("5smm_10" "AwardBIOS v4.51PG - Revision 1.0" (:linear #xC0000 #x40000 "5smm/5SMM.10"))
         ("5smm_12bcq" "AwardBIOS v4.51PG - Revision 1.2b (Compaq OEM)" (:linear #xC0000 #x40000 "5smm/chip30.bin"))
         ("5smm_f1" "AwardBIOS v4.51PG - Revision F1" (:linear #xC0000 #x40000 "5smm/5smm.f1")))
  :aliases ("Compaq Presario 5301" "Compaq Presario 5304" "Compaq Presario 54xx"))

(defpc "aptiva2187" "[SiS 530] IBM Aptiva 2187"
  :type :sockets7 :cpu (:socket5-7)
  :clock (60000000 100000000) :millivolts (1800 3520) :multiplier (1.5 6.0)
  :chipset :sis-530 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:video :fdc :lpt-pri :uart-pri :uart-sec :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :sis6306-onboard
  :sound :ess-solo1-onboard
  :devices (:sis-530 :it8661f :sst-flash-29ee020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 5) (#x01 :southbridge) (#x02 :agpbridge) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0F :normal 1 2 3 4) (#x0C :normal 4 1 2 3) (#x0B :normal 3 4 1 2))
  :spd (:spd-type-sdram #x3 #x200)
  :bios ((nil nil (:linear #xC0000 #x40000 "aptiva2187/tp110320.BIN")))
  :aliases ("IBM Tupelo" "USI Pro-263"))

(defpc "5sg100" "[SiS 5591] Gigabyte GA-5SG100"
  :type :sockets7 :cpu (:socket5-7)
  :clock (60000000 100000000) :millivolts (2000 3520) :multiplier (1.5 5.5)
  :chipset :sis-5591 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5591-1997 (:w83877 :w83877tf :w83877-3f0) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x09 :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0D :normal 3 4 1 2) (#x0F :normal 4 1 2 3) (#x02 :agpbridge))
  :bios ((nil nil (:linear #xE0000 #x20000 "5sg100/5sg.20g"))))

(defpc "tx100" "[VIA VPX] Zida TX100"
  :type :sockets7 :cpu (:socket5-7)
  :clock (60000000 100000000) :millivolts (1800 3200) :multiplier (1.5 6.0)
  :chipset :via-apollo-vpx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-vpx :via-vt82c586b :it8661f :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x07 :southbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("tx100" "AMIBIOS 6 (071595) - Revision 1.08" (:linear #xE0000 #x20000 "tx100/T13D108E.rom"))
         ("tx100_101" "AMIBIOS 6 (071595) - Revision 1.01" (:linear #xE0000 #x20000 "tx100/5vim001.bin"))))

(defpc "ax59pro" "[VIA MVP3] AOpen AX59 Pro"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 124242424) :millivolts (1300 3520) :multiplier (1.5 5.5)
  :chipset :via-apollo-mvp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-mvp3 :via-vt82c586b (:w83877 :w83877tf :w83877-250) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 0 0) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ax59pro/AX59P236.BIN"))))

(defpc "k6bv3p_a" "[VIA MVP3] DFI K6BV3+ (rev. A+)"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 100000000) :millivolts (2000 3500) :multiplier (1.5 5.5)
  :chipset :via-apollo-mvp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (16384 786432 16384) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-mvp3 :via-vt82c586b (:fdc37c669 #x0) :winbond-flash-w29c011a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 5) (#x07 :southbridge 0 0 0 5) (#x08 :normal 1 2 3 5) (#x09 :normal 2 3 5 1) (#x0A :normal 3 5 1 2) (#x0B :normal 5 1 2 3) (#x01 :agpbridge 1 2 3 5))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "k6bv3p_a/KB3A0805.BIN"))))

(defpc "ficva503p" "[VIA MVP3] FIC VA-503+"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 124242424) :millivolts (2000 3200) :multiplier (1.5 5.5)
  :chipset :via-apollo-mvp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-mvp3 :via-vt82c586b (:w83877 :w83877tf :w83877-3f0) :sst-flash-39sf010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "ficva503p/je4333.bin"))))

(defpc "ficva503a" "[VIA MVP3] FIC VA-503A"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 124242424) :millivolts (1800 3100) :multiplier (1.5 5.5)
  :chipset :via-apollo-mvp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp :ac97)
  :ram (8192 786432 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :wm9701a
  :devices (:via-mvp3 :via-vt82c686a :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ficva503a/jn4116.bin"))))

(defpc "5emapro" "[VIA MVP3] Soyo 5EMA PRO"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 124242424) :millivolts (2000 3520) :multiplier (1.5 5.5)
  :chipset :via-apollo-mvp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-mvp3 :via-vt82c686a :sst-flash-39sf010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "5emapro/5emo1aa2.bin"))))

(defpc "delhi3" "[VIA MVP3] TriGem Delhi-III"
  :type :sockets7 :cpu (:socket5-7)
  :clock (66666667 124242424) :millivolts (2000 3520) :multiplier (1.5 5.5)
  :chipset :via-apollo-mvp3 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cs4235-onboard
  :devices (:via-mvp3 :via-vt82c596a (:w83877 :w83877tf :w83877-250) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x13 :normal 1 2 3 4) (#x12 :normal 2 3 4 1))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("delhi3" "AMIBIOS 6 (071595) - Revision 1.20 (eMachines eTower 3__k)" (:linear #xC0000 #x40000 "delhi3/DELHI3.ROM"))
         ("delhi3_nonoem" "AMIBIOS 6 (071595) - Revision 1.01" (:linear #xC0000 #x40000 "delhi3/DELHI3_nonoem.ROM")))
  :aliases ("eMachines eTower 3__k"))

(defpc "ap61" "[i450KX] AOpen AP61"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 8.0)
  :chipset :intel-450kx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 262144 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #x8F0
  :ide :ide-cmd646
  :devices (:nvr-at :i450kx :sio-zb (:fdc37c6xx :fdc37c665) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x19 :northbridge) (#x14 :northbridge-sec) (#x02 :southbridge) (#x07 :ide #xFE #xFF 0 0) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "ap61/ap61r120.bin"))))

(defpc "aurora" "[i450KX] Intel Performance/AU"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 8.0)
  :chipset :intel-450kx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 524288 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec)
  :kbc-p1 #x44F0
  :devices (:i450kx :piix (:pc87306 :pcx730x-ami) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x19 :northbridge) (#x14 :northbridge-sec) (#x02 :southbridge) (#x06 :normal 1 2 3 4) (#x0A :normal 4 1 2 3) (#x0C :normal 3 4 1 2) (#x0E :normal 2 3 4 1))
  :bios (("aurora" "Intel AMIBIOS - Revision 1.00.09.CG0" (:intel-inverted #x40000 "aurora/1009CG0_.BIO"))
         ("bravomst6150" "Intel AMIBIOS - Revision 1.00.01.CG0Q (AST Bravo MS-T 6150)" (:intel-inverted #x40000 "aurora/1001CG0Q.BIO"))
         ("prolinea6xxxe" "Intel AMIBIOS - Revision 1.00.01.CG0P (Compaq ProLinea 6___e)" (:intel-inverted #x40000 "aurora/1001CG0P.BIO"))
         ("aurora_gateway" "Intel AMIBIOS - Revision 1.00.05.CG0T (Gateway MBDSAC02_A_WW)" (:intel-inverted #x40000 "aurora/1005CG0T.BIO"))
         ("aurora_06" "Intel AMIBIOS - Revision 1.00.06.CG0" (:intel-inverted #x40000 "aurora/1006CG0_.BIO"))
         ("dimensionxpspro" "Intel AMIBIOS - Revision A01 (Dell Dimension XPS Pro___)" (:intel-inverted #x40000 "aurora/DELL.ROM"))
         ("pc360_6598" "Intel AMIBIOS - Revision LTKT16AUS [IBM PC 360 S___ (Type 6598)]" (:intel-inverted #x40000 "aurora/1B14CG0M.BIO")))
  :aliases ("Intel Aurora" "AST Bravo MS-T 6150" "Compaq ProLinea 6___e" "Dell Dimension XPS Pro___" "Gateway MBDSAC02_A_WW" "IBM PC 360 S___ (Type 6598)"))

(defpc "p6rp4" "[i450GX] ASUS P/I-P6RP4"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 8.0)
  :chipset :intel-450gx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 524288 8192) :nvram 128
  :flags (:ide-pri :ide-sec)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :ide :ide-cmd646
  :devices (:nvr-at :i450gx :sio-zb (:fdc37c6xx :fdc37c665) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x19 :northbridge) (#x14 :northbridge-sec) (#x02 :southbridge) (#x08 :ide) (#x07 :normal 1 2 3 4) (#x06 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x04 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p6rp4/OR6I0106.SMC"))))

(defpc "ficpo6000" "[i450GX] FIC PO-6000"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 8.0)
  :chipset :intel-450gx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 524288 8192) :nvram 256
  :flags (:ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :ide :ide-cmd646
  :devices (:i450gx :sio-zb (:pc87306 :pcx730x-phoenix-42) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x19 :northbridge) (#x14 :northbridge-sec) (#x02 :southbridge) (#x03 :normal 1 2 3 4) (#x04 :normal 2 3 4 1) (#x05 :normal 3 4 1 2) (#x06 :normal 4 1 2 3) (#x0C :ide))
  :bios (("405F05C" "PhoenixBIOS 4.05 - Revision 405F05C (No CD-ROM Boot support)" (:linear #xE0000 #x20000 "ficpo6000/405F05C.ROM"))
         ("405F03C" "PhoenixBIOS 4.05 - Revision 405F03C (CD-ROM Boot support)" (:linear #xE0000 #x20000 "ficpo6000/405F03C.ROM"))))

(defpc "acerv60n" "[i440FX] Acer V60N"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2500 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 393216 8192) :nvram 512
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440fx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x0D :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x12 :normal 4 1 2 3) (#x0C :normal 2 3 4 1))
  :spd (:spd-type-sdram #x7 #x80)
  :bios ((nil nil (:linear #xE0000 #x20000 "acerv60n/V60NE5.BIN"))))

(defpc "p65up5_cp6nd" "[i440FX] ASUS P/I-P65UP5 (C-P6ND)"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1048576 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3-ioapic (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010 (:ioapic-validated-up :ioapic-params))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p65up5/ND6I0218.AWD"))))

(defpc "8600ttc" "[i440FX] Biostar MB-8600TTC"
  :type :socket8 :cpu (:socket8)
  :clock (50000000 66666667) :millivolts (2900 3300) :multiplier (2.0 5.5)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:fdc37c669 #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "8600ttc/TTC0715B.ROM"))))

(defpc "686nx" "[i440FX] Gigabyte GA-686NX"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (2.0 5.5)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:um8669f #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "686nx/6nx.140"))))

(defpc "ap440fx" "[i440FX] Intel AP440FX"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (2.0 3.5)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:video :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :video :s3-virge-325-onboard-pci
  :sound :cs4236b-onboard
  :devices (:i440fx :piix3 (:pc87307 :pcx730x-ami :pcx7307-pc87307 :pcx7307-rtc) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 3 0 0 0) (#x11 :normal 1 3 2 4) (#x13 :normal 2 1 3 4) (#x0B :normal 3 2 1 4) (#x07 :southbridge 0 0 0 4))
  :bios ((nil nil (:intel-inverted #x40000 "ap440fx/1011CT1_.BIO" "ap440fx/1011CT1_.RCV")))
  :aliases ("Intel Apollo"))

(defpc "vs440fx" "[i440FX] Intel VS440FX"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (2.0 3.5)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :cs4236-onboard
  :devices (:i440fx :piix3 (:pc87307 :pcx730x-ami :pcx7307-pc87307 :pcx7307-rtc) :intel-flash-bxt-ami)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0B :normal 1 2 3 4) (#x0F :normal 4 1 2 3) (#x11 :normal 3 4 1 2) (#x13 :normal 2 3 4 1) (#x07 :southbridge))
  :bios (("vs440fx" "Intel AMIBIOS - Revision 1.00.18.CS1" (:intel-inverted #x40000 "vs440fx/1018CS1_.BIO" "vs440fx/1018CS1_.BI1"))
         ("powermate17x0_02" "Intel AMIBIOS - Revision 1.00.02.CS1K (NEC)" (:intel-inverted #x40000 "vs440fx/1002cs1k.bio" "vs440fx/1002cs1k.bi1"))
         ("powermate17x0" "Intel AMIBIOS - Revision 1.00.03.CS1K (NEC)" (:intel-inverted #x40000 "vs440fx/1003cs1k.bio" "vs440fx/1003cs1k.bi1"))
         ("bravomst6200" "Intel AMIBIOS - Revision 1.00.05.CS1Q (AST)" (:intel-inverted #x40000 "vs440fx/1005CS1Q.BIO" "vs440fx/1005CS1Q.BI1"))
         ("dellvenus" "Intel AMIBIOS - Revision 1.00.06.CS1J (Dell)" (:intel-inverted #x40000 "vs440fx/1006CS1J.BIO" "vs440fx/1006CS1J.BI1"))
         ("millenniapro1" "Intel AMIBIOS - Revision 1.00.07.CS15 (Micron)" (:intel-inverted #x40000 "vs440fx/1007cs15.bio" "vs440fx/1007cs15.bi1"))
         ("gw2kvenus" "Intel AMIBIOS - Revision 1.00.11.CS1T (Gateway 2000)" (:intel-inverted #x40000 "vs440fx/1011CS1T.BIO" "vs440fx/1011CS1T.BI1")))
  :aliases ("Intel Venus" "AST Bravo MS-T 6180" "AST Bravo MS-T 6200" "Dell Dimension XPS Pro___n" "Gateway 2000 G6 FPC" "Micron ClientPro XVI" "Micron Millennia Pro 1" "NEC PowerMate MT 17_0" "NEC PowerMate PM 17_0" "NEC PowerMate Pro2___"))

(defpc "lgibmx61" "[i440FX] LG IBM Multinet x61"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2500 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (40960 524288 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:w83877 :w83877f :w83877-250) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x0C :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0E :normal 3 4 1 2) (#x0F :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "lgibmx61/bios.rom")))
  :aliases ("MSI MS-6106"))

(defpc "m6mi" "[i440FX] Micronics M6Mi"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2900 3300) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 786432 8192) :nvram 512
  :flags (:gameport :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440fx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x12 :normal 1 2 3 4) (#x11 :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x0F :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "m6mi/M6MI05.ROM"))))

(defpc "mb600n" "[i440FX] PC Partner MB600N"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 524288 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:fdc37c669 #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "mb600n/60915cs.rom")))
  :aliases ("Aristo AM-600FX"))

(defpc "6dxp" "[i440FX] Zida Tomato 6DXP"
  :type :socket8 :cpu (:socket8)
  :clock (60000000 66666667) :millivolts (2100 3500) :multiplier (2.0 3.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1048576 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:um8669f #x0) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x10 :normal 1 2 3 4) (#x11 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3))
  :bios (("6dxp" "AwardBIOS v4.51PG - Revision 1.1" (:linear #xE0000 #x20000 "6dxp/6DXP_11.BIN"))
         ("6dxp102" "AwardBIOS v4.51PG - Revision 1.02" (:linear #xE0000 #x20000 "6dxp/6dxp102e.bin"))))

(defpc "m729" "[ALi ALADDiN-PRO II] PC Chips M729"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :ali-aladdin-pro-ii :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:gameport :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:ali1621 :ali1543c :winbond-flash-w29c010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x14 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x10 :normal 3 4 1 2))
  :spd (:spd-type-sdram #x7 #x200)
  :bios ((nil nil (:linear #xE0000 #x20000 "m729/M729NEW.BIN"))))

(defpc "acerv62x" "[i440FX] Acer V62X"
  :type :slot1 :cpu (:slot1)
  :clock (60000000 66666667) :millivolts (2800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440fx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-apm) (:sst-flash-29ee020 :sst-force-128))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 5 0 0 4) (#x10 :normal 3 4 1 2) (#x12 :normal 4 1 2 3) (#x0D :normal 2 3 4 1) (#x0E :normal 1 2 3 4) (#x0F :normal 2 3 4 1))
  :spd (:spd-type-edo #x7 #x100)
  :bios (("acerv62x" "Acer BIOS V2.1 - Release 1.0 C0 S1" (:linear #xC0000 #x40000 "acerv62x/v62xc0s1.bin"))
         ("acerv62x_c0" "Acer BIOS V2.1 - Release 1.0 C0" (:linear #xC0000 #x40000 "acerv62x/v62xc0.bin")))
  :aliases ("Acer AcerPower 9606WC" "Acer AcerPower 9606NC"))

(defpc "p6kdi" "[i440FX] AIR P6KDI"
  :type :slot1 :cpu (:slot1)
  :clock (60000000 66666667) :millivolts (2800 3500) :multiplier (1.5 4.5)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440fx :piix3 (:fdc37c93x :fdc37xxx2 :fdc37c93x-normal) :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 0 4) (#x08 :scsi 4 0 0 0) (#x09 :normal 1 2 3 4) (#x0A :normal 4 1 2 3) (#x0B :normal 3 4 1 2) (#x0C :normal 2 3 4 1) (#x0D :normal 1 2 3 4))
  :bios (("p6kdi" "AMIBIOS 6 (071595) - Revision 3.0" (:linear #xC0000 #x40000 "p6kdi/P6KDI_~2.BIN"))
         ("p6kdi10y" "AMIBIOS 6 (071595) - Revision 1.0Y" (:linear #xC0000 #x40000 "p6kdi/p6kdi10y.rom"))
         ("p6kdi20y" "AMIBIOS 6 (071595) - Revision 2.0Y" (:linear #xC0000 #x40000 "p6kdi/p6kdi20y.rom")))
  :aliases ("Advanced Integration Research P6KDI"))

(defpc "p65up5_cpknd" "[i440FX] ASUS P/I-P65UP5 (C-PKND)"
  :type :slot1 :cpu (:slot1)
  :clock (50000000 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 1048576 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3-ioapic (:w83877 :w83877f :w83877-3f0) :sst-flash-29ee010 (:ioapic :ioapic-params))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "p65up5/NDKN0218.AWD"))))

(defpc "kn97" "[i440FX] ASUS KN97"
  :type :slot1 :cpu (:slot1)
  :clock (60000000 83333333) :millivolts (2800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 786432 8192) :nvram 128
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-holtek #x4800) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:w83877 :w83877f :w83877-3f0) :intel-flash-bxt :lm78)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3))
  :bios ((nil nil (:linear #xE0000 #x20000 "kn97/0116I.001"))))

(defpc "fickn6000" "[i440FX] FIC KN-6000"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (2800 3500) :multiplier (1.5 5.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-via #x424600) :kbc-p1 #xCF0
  :devices (:nvr-at :i440fx :piix3 (:w83877 :w83877f :w83877-250) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 1 2 3 4))
  :bios ((nil nil (:linear #xE0000 #x20000 "fickn6000/626ha14.rom"))))

(defpc "dualfortress" "[i440FX] Micronics Dual Fortress"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (2800 3500) :multiplier (1.5 5.0)
  :chipset :intel-440fx :bus (:isa :isa16 :ps2-ports :pci :usb)
  :ram (40960 1048576 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440fx :piix3 (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal) :intel-flash-bxt :lm78)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x11 :normal 4 1 2 3) (#x12 :normal 3 4 1 2) (#x13 :normal 2 3 4 1) (#x14 :normal 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "dualfortress/FORTM03.ROM")))
  :aliases ("Micronics 09-00301-xx"))

(defpc "lx6" "[i440LX] ABIT AB-LX6"
  :type :slot1 :cpu (:slot1)
  :clock (60000000 83333333) :millivolts (1500 3500) :multiplier (2.0 5.5)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440lx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0B :normal 3 4 1 2) (#x0D :normal 2 3 4 1) (#x0F :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("lx6" "AwardBIOS v4.51PG - Revision LY" (:linear #xE0000 #x20000 "lx6/LX6C_LY.bin"))
         ("lx6_pz" "AwardBIOS v4.51PG - Revision PZ (Beta)" (:linear #xE0000 #x20000 "lx6/LX6C_PZ.B00"))))

(defpc "bravomst6233" "[i440LX] AST Bravo MS 6xxx"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 5.0)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:video :sound :nic-pri :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64gtb-onboard
  :sound :ess-1869-onboard
  :net :i82557b-onboard
  :devices (:i440lx :piix4 (:pc87307 :pcx730x-15c :pcx730x-phoenix-42 :pcx7307-pc87307) :intel-flash-bxt :lm78)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x02 :video 3 0 0 0) (#x03 :network 4 0 0 0) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x07 :southbridge) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("bravomst6233" "PhoenixBIOS 4.0 Release 6.0 - Revision 15C" (:linear #xC0000 #x40000 "bravomst6233/NORTONTR.BIN"))
         ("bravomst6233_07c" "PhoenixBIOS 4.0 Release 6.0 - Revision 07C" (:linear #xC0000 #x40000 "bravomst6233/ast440lx.bin"))
         ("bravomst6233_11c" "PhoenixBIOS 4.0 Release 6.0 - Revision 11C" (:linear #xC0000 #x40000 "bravomst6233/NORTONTR.11C"))
         ("bravomst6233_13c" "PhoenixBIOS 4.0 Release 6.0 - Revision 13C" (:linear #xC0000 #x40000 "bravomst6233/NORTONTR.13C")))
  :aliases ("AST Bravo MS 6233" "AST Bravo MS 6266" "AST Bravo MS 6300" "AST Bravo MS 6333" "Samsung BA41-10019V"))

(defpc "optiplexgxa" "[i440LX] Dell OptiPlex GXa"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 5.0) :not-cpu (:cpu-pentiumpro :cpu-cyrix3s)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:video :sound :apm :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :cs4236b-onboard
  :devices (:i440lx :piix4 :dec21152 (:pc87307 :pcx730x-phoenix-42 :pcx7307-pc87307) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x07 :southbridge 0 0 0 4) (#x00 :northbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4) (#x11 :network 4 0 0 0) (#x0E :normal 3 4 2 1) (#x0D :normal 2 1 3 4) (#x0F :bridge) (#x09 :normal 1 2 3 4) (#x0A :normal 4 2 1 3) (#x0B :normal 1 3 4 2))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "optiplexgxa/DELL.ROM")))
  :aliases ("Dell System Tabasco" "Dell OptiPlex NX"))

(defpc "al440lx" "[i440LX] Intel AL440LX"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 5.0)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:gameport :sound :apm :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :ymf715-onboard
  :devices (:i440lx :piix4 (:pc87307 :pcx730x-ami :pcx7307-pc97307) :intel-flash-bxt :lm78-al440lx)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 4 1 2 3) (#x0F :normal 3 4 1 2) (#x10 :normal 2 3 4 1) (#x07 :southbridge) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("al440lx" "PhoenixBIOS 4.0 Release 6.0 - Revision P14-0031" (:intel #x40000 "al440lx/P14-0031.BIO" "al440lx/P14-0031.BI1"))
         ("al440lx_p04" "PhoenixBIOS 4.0 Release 6.0 - Revision P04-0014" (:intel #x40000 "al440lx/P04-0014.BIO" "al440lx/P04-0014.BI1"))
         ("pb800" "PhoenixBIOS 4.0 Release 6.0 - Revision P07-0009 (Packard Bell PB80x)" (:intel #x40000 "al440lx/ALP0711A.BIO" "al440lx/ALP0711A.BI1"))
         ("pcv2xx" "PhoenixBIOS 4.0 Release 6.0 - Revision P07-0016 (Sony Vaio PCV-2xx)" (:intel #x40000 "al440lx/P07-0016.BIO" "al440lx/P07-0016.BI1"))
         ("pavilion8190us" "PhoenixBIOS 4.0 Release 6.0 - Revision P07-0024 (HP Pavilion 8190US)" (:intel #x40000 "al440lx/P07-0024.BIO" "al440lx/P07-0024.BI1"))
         ("clpro766xi" "PhoenixBIOS 4.0 Release 6.0 - Revision P11-0019 (Micron ClientPro 766XI)" (:intel #x40000 "al440lx/P11-0019.BIO" "al440lx/P11-0019.BI1"))
         ("gwastoria" "PhoenixBIOS 4.0 Release 6.0 - Revision P18-0023 (Gateway Astoria)" (:intel #x40000 "al440lx/P18-0023.BIO" "al440lx/P18-0023.BI1")))
  :aliases ("Intel Atlanta" "Gateway Astoria" "HP Pavilion 8190US" "Micron ClientPro 766XI" "Packard Bell PB80x" "Sony Vaio PCV-2xx"))

(defpc "spitfire" "[i440LX] Micronics Spitfire"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440lx :piix4e (:fdc37c93x :fdc37xxx5 :fdc37c93x-normal :fdc37c93x-no-nvr) :intel-flash-bxt :lm78)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x08 :video 1 2 0 0) (#x12 :normal 1 2 3 4) (#x11 :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x07 :southbridge) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "spitfire/SPIHM.02"))))

(defpc "ms6117" "[i440LX] MSI MS-6117"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 75000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440lx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0E :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x11 :normal 4 1 2 3) (#x12 :normal 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("ms6117a" "AMIBIOS 6 (071595) - Revision 2.0" (:linear #xE0000 #x20000 "ms6117/A617MS20.ROM"))
         ("ms6117aj" "AMIBIOS 6 (071595) - Revision 1.10j (Japanese)" (:linear #xE0000 #x20000 "ms6117/A617J110.ROM"))
         ("ms6117asc" "AMIBIOS 6 (071595) - Revision 3.11sc (Simplified Chinese)" (:linear #xE0000 #x20000 "ms6117/A617C311.ROM"))
         ("ms6117atc" "AMIBIOS 6 (071595) - Revision 4.10tc (Traditional Chinese)" (:linear #xE0000 #x20000 "ms6117/A617C410.ROM"))
         ("ms6117w" "AwardBIOS v4.51PG - Revision 3.2" (:linear #xC0000 #x40000 "ms6117/W617MS32.BIN"))
         ("ms6117wp" "AwardBIOS v4.51PG - Revision 3.2 [Patched for larger drives]" (:linear #xC0000 #x40000 "ms6117/611732x_patched.BIN"))
         ("ms6117wfs" "AwardBIOS v4.51PG - Revision 1.4 (Fujitsu-Siemens OEM)" (:linear #xE0000 #x20000 "ms6117/AWARD 1.04 .BIN"))
         ("ms6117wlg" "AwardBIOS v4.51PG - Revision 1.02 (LG IBM Multinet x7E)" (:linear #xC0000 #x40000 "ms6117/BIOS.BIN"))
         ("ms6117wvi" "AwardBIOS v4.51PG - Revision 1.5 (Viglen Vig67M)" (:linear #xE0000 #x20000 "ms6117/w617v115.bin")))
  :aliases ("LG IBM Multinet x7E" "Viglen Vig67M"))

(defpc "ma30d" "[i440LX] NEC Mate NX MA30D"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440lx :bus (:ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i440lx :piix4e :nec-mate-unk (:fdc37c67x :fdc37xxx2 :fdc37xxxx-370) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0A :sound 2 3 4 1) (#x14 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x0E :normal 4 1 2 3) (#x0C :normal 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 3 0 0 0))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ma30d/BIOS.ROM")))
  :aliases ("NEC Mate NX MA23D"))

(defpc "in440ex" "[i440EX] BCM IN440EX"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-gd-onboard
  :sound :ess-solo1-onboard
  :devices (:i440ex :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :amd-flash-29f020a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x0D :video 3 4 1 2) (#x11 :sound 2 3 4 1) (#x13 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("in440ex" "AwardBIOS v4.51PG - Revision 1.03" (:linear #xC0000 #x40000 "in440ex/654103.bin"))
         ("in440ex_100" "AwardBIOS v4.51PG - Revision 1.00" (:linear #xC0000 #x40000 "in440ex/655100.bin"))
         ("equium3000m_100" "AwardBIOS v4.51PG - Revision 1.00 (Toshiba Equium 3000M)" (:linear #xC0000 #x40000 "in440ex/659100.bin"))
         ("equium3000m" "AwardBIOS v4.51PG - Revision 1.01 (Toshiba Equium 3000M)" (:linear #xC0000 #x40000 "in440ex/659101.bin"))
         ("gobipc" "AwardBIOS v4.51PG - Revision 1.02 (Gobi Internet PC)" (:linear #xC0000 #x40000 "in440ex/GOBI.BIN"))
         ("pcve2xx" "PhoenixBIOS 4.0 Release 6.0 (Sony Vaio PCV-E2xx)" (:linear #xC0000 #x40000 "in440ex/B018TV0K.ROM")))
  :aliases ("Gobi Internet PC" "Toshiba Equium 3000M" "Sony Kokomo" "Sony Vaio PCV-E2xx"))

(defpc "in440exd" "[i440EX] BCM IN440EX-D"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :ess-solo1-onboard
  :devices (:i440ex :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :amd-flash-29f020a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x0D :video 3 4 1 2) (#x11 :sound 2 3 4 1) (#x13 :normal 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("in440exd" "AwardBIOS v4.51PG - Revision 1.02" (:linear #xC0000 #x40000 "in440exd/852102.bin"))
         ("in440exd_100" "AwardBIOS v4.51PG - Revision 1.00" (:linear #xC0000 #x40000 "in440exd/852100.bin"))
         ("americanpro" "AwardBIOS v4.51PG - Revision 1.01 (CompUSA PC American Pro)" (:linear #xC0000 #x40000 "in440exd/208529850103377_A03_Award_PCI_PNP_686_138086729_U22_Winbond_W29020P-90.bin")))
  :aliases ("CompUSA PC American Pro"))

(defpc "optiplexe1" "[i440EX] Dell OptiPlex E1"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 5.0)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cs4236b-onboard
  :devices (:i440ex :piix4e :dec21152 (:pc87309 :pcx730x-phoenix-42 :pc87309-pc87309) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x07 :southbridge 0 0 0 4) (#x00 :northbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4) (#x11 :network 4 0 0 0) (#x0E :normal 3 4 2 1) (#x0D :normal 2 1 3 4) (#x0F :bridge) (#x09 :normal 1 2 3 4) (#x0A :normal 4 2 1 3) (#x0B :normal 1 3 4 2))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("optiplexe1" "Phoenix ROM BIOS PLUS 1.10 - Revision A04" (:linear #xC0000 #x40000 "optiplexe1/DELL.ROM"))
         ("optiplexe1_a03" "Phoenix ROM BIOS PLUS 1.10 - Revision A03" (:linear #xC0000 #x40000 "optiplexe1/A03.ROM")))
  :aliases ("Dell System Apex"))

(defpc "brio83xx" "[i440EX] HP Brio 83xx"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 262144 8192) :nvram 256
  :flags (:video :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :s3-trio64v2dx-onboard-pci
  :devices (:i440ex :piix4 (:fdc37c67x :fdc37xxx5) :sst-flash-29ee020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x14 :video 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "brio83xx/QHL0700.rom")))
  :aliases ("MiTAC/Trigon PX6400LX" "HP Taroko Lite"))

(defpc "vectravecs7" "[i440EX] HP Vectra VE C/xxx Series 7"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440ex :piix4e (:pc87309 :pcx730x-phoenix-42 :pc87309-pc87309) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("vectravecs7" "AMIBIOS 6 (071595) - Revision HS.01.06" (:linear #xC0000 #x40000 "vectravecs7/HS0106.ROM"))
         ("vectravecs7_0105" "AMIBIOS 6 (071595) - Revision HS.01.05" (:linear #xC0000 #x40000 "vectravecs7/HS0105.ROM")))
  :aliases ("FIC VL-609"))

(defpc "p6i440e2" "[i440EX] QDI EXCELLENT II"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 83333333) :millivolts (1800 3500) :multiplier (3.0 8.0)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440ex :piix4 (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :sst-flash-29ee010 :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xE0000 #x20000 "p6i440e2/E2_v14sl.bin")))
  :aliases ("QDI P6I440EX/MATX"))

(defpc "como" "[i440EX] TriGem Como"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 5.0) :not-cpu (:cpu-cyrix3s)
  :chipset :intel-440ex :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 262144 8192) :nvram 256
  :flags (:sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cs4235-onboard
  :devices (:i440ex :piix4e (:fdc37mx0x :fdc37m60x :fdc37xxx2 :fdc37c93x-no-nvr :fdc37xxxx-370) :intel-flash-bxt :lm78)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 3 4) (#x07 :southbridge 0 0 0 4) (#x0B :normal 3 4 1 2) (#x12 :normal 2 3 4 1) (#x13 :normal 1 2 3 4))
  :bios (("como" "AMIBIOS 6 (071595) - Revision 1.12 (eMachines OEM)" (:linear #xC0000 #x40000 "como/COMO.ROM"))
         ("como_olivetti" "AMIBIOS 6 (071595) - Revision 1.08 (Olivetti OEM)" (:linear #xC0000 #x40000 "como/COMO_Olivetti_OEM.ROM")))
  :aliases ("TriGem Como-3" "Olivetti M24KD" "Olivetti M3000 MT/DT" "eMachines eTower 333i" "Sotec Micro PC Station 3__"))

(defpc "be6ii" "[i440BX] ABIT AB-BE6-II"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :ide-ter :ide-qua :usb)
  :kbc-p1 #xCF0
  :ide :ide-hpt366-ter-qua-onboard
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020 :w83782d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x13 :ide 3 4 1 2) (#x11 :normal 2 3 4 1) (#x0F :normal 4 1 2 3) (#x0D :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x09 :normal 1 2 3 4) (#x08 :normal 3 4 1 2) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("be6ii_70" "AwardBIOS v6.00PG - Revision 70" (:linear #xC0000 #x40000 "be6ii/Beh_70.bin"))
         ("be6ii_np" "AwardBIOS v6.00PG - Revision NP" (:linear #xC0000 #x40000 "be6ii/BEH_NP.BIN"))
         ("be6ii_ny" "AwardBIOS v6.00PG - Revision NY" (:linear #xC0000 #x40000 "be6ii/BEH_NY.BIN"))
         ("be6ii_nz" "AwardBIOS v6.00PG - Revision NZ" (:linear #xC0000 #x40000 "be6ii/BEH_NZ.BIN"))
         ("be6ii_po" "AwardBIOS v6.00PG - Revision PO" (:linear #xC0000 #x40000 "be6ii/BEH_PO.BIN"))
         ("be6ii_qj" "AwardBIOS v6.00PG - Revision QJ" (:linear #xC0000 #x40000 "be6ii/BEH_QJ.BIN"))
         ("be6ii_rv" "AwardBIOS v6.00PG - Revision RV" (:linear #xC0000 #x40000 "be6ii/BEH_RV.BIN"))
         ("be6ii_sh" "AwardBIOS v6.00PG - Revision SH" (:linear #xC0000 #x40000 "be6ii/BEH_SH.BIN"))
         ("be6ii_uh" "AwardBIOS v6.00PG - Revision UH" (:linear #xC0000 #x40000 "be6ii/BEH_UH.BIN"))
         ("be6ii_vn" "AwardBIOS v6.00PG - Revision VN" (:linear #xC0000 #x40000 "be6ii/beh_vn.Bin"))
         ("be6ii_xu" "AwardBIOS v6.00PG - Revision XU" (:linear #xC0000 #x40000 "be6ii/BEH_XU.BIN"))))

(defpc "bf6" "[i440BX] ABIT AB-BF6"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 133333333) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 3 4 1 2) (#x09 :normal 2 1 4 3) (#x0B :normal 4 1 2 3) (#x11 :normal 1 2 3 4) (#x0D :normal 3 4 1 2) (#x0F :normal 2 3 4 1) (#x13 :normal 3 3 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "bf6/Beh_70.bin"))))

(defpc "bx6" "[i440BX] ABIT AB-BX6"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 133333333) :millivolts (1500 3500) :multiplier (2.0 5.5)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0B :normal 3 4 1 2) (#x0D :normal 2 3 4 1) (#x0F :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("bx6" "AwardBIOS v4.51PG - Revision EG" (:linear #xE0000 #x20000 "bx6/BX6_EG.BIN"))
         ("bx6_CW" "AwardBIOS v4.51PG - Revision CW" (:linear #xE0000 #x20000 "bx6/BX6_CW.BIN"))
         ("bx6_GQ" "AwardBIOS v4.51PG - Revision GQ" (:linear #xE0000 #x20000 "bx6/BX6_GQ.BIN"))
         ("bx6_JL" "AwardBIOS v4.51PG - Revision JL" (:linear #xE0000 #x20000 "bx6/BX6_JL.BIN"))
         ("bx6_qs" "AwardBIOS v4.51PG - Revision QS" (:linear #xE0000 #x20000 "bx6/BX6_QS.bin"))))

(defpc "ax6bc" "[i440BX] AOpen AX6BC"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 112121212) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :sst-flash-29ee020 :gl518sm-2d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("ax6bc" "AwardBIOS v4.60PGMA - Revision R2.59" (:linear #xC0000 #x40000 "ax6bc/AX6BC_R2.59.bin"))
         ("ax6bc_451pg" "AwardBIOS v4.51PGM - Revision R1.10" (:linear #xC0000 #x40000 "ax6bc/ax6bc110.bin"))
         ("ax6bc_rm" "AwardBIOS v4.60PGMA - Revision R2.20 (RM Accelerator 350P2XB/450P3XB)" (:linear #xC0000 #x40000 "ax6bc/ax6bc220.bin")))
  :aliases ("RM Accelerator 350P2XB" "RM Accelerator 450P3XB"))

(defpc "p2bls" "[i440BX] ASUS P2B-LS"
  :type :slot1 :cpu (:slot1)
  :clock (50000000 112121212) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:nic-pri :apm :acpi :ide-pri :ide-sec :scsi :usb)
  :kbc-p1 #xCF0
  :net :i82558b-onboard
  :scsi :aic7890-pci
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr :w83977-panswout-pwrbtn) :ics9150-08 :sst-flash-39sf020 :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x04 :southbridge 1 2 3 4) (#x06 :scsi 4 1 2 3) (#x07 :network 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("p2bls" "AwardBIOS v4.51PG - Revision 1014 Beta 003" (:linear #xC0000 #x40000 "p2bls/1014ls.003"))
         ("p2bls_coreboot" "coreboot 26.09" (:linear #xC0000 #x40000 "p2bls/coreboot.rom"))))

(defpc "p3bf" "[i440BX] ASUS P3B-F"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr :w83977-panswout-lid) :ics9250-08 :sst-flash-39sf020 :as99127f)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x04 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x0E :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "p3bf/1008f.004"))))

(defpc "optiplexgx1" "[i440BX] Dell OptiPlex GX1"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 5.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :cs4236b-onboard
  :devices (:i440bx :piix4e :dec21152 (:pc87309 :pcx730x-phoenix-42 :pc87309-pc87309) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x07 :southbridge 0 0 0 4) (#x00 :northbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4) (#x11 :network 4 0 0 0) (#x0E :normal 3 4 2 1) (#x0D :normal 2 1 3 4) (#x0F :bridge) (#x09 :normal 1 2 3 4) (#x0A :normal 4 2 1 3) (#x0B :normal 1 3 4 2))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("optiplexgx1" "Phoenix ROM BIOS PLUS 1.10 - Revision A10" (:linear #xC0000 #x40000 "optiplexgx1/DELL.ROM"))
         ("optiplexgx1_a09" "Phoenix ROM BIOS PLUS 1.10 - Revision A09" (:linear #xC0000 #x40000 "optiplexgx1/A09.ROM")))
  :aliases ("Dell System Banff"))

(defpc "ergox365" "[i440BX] Fujitsu ErgoPro x365"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:sound :nic-pri :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :cs4235-onboard
  :net :i82558b-onboard
  :devices (:i440bx :piix4e (:fdc37c67x :fdc37xxx5 :fdc37xxxx-370) :sst-flash-39sf040)
  :pci-config :type-1
  :pci-slots ((#x14 :normal 1 2 3 4) (#x12 :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x00 :northbridge) (#x08 :network 3 0 0 0))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #x80000 #x80000 "ergox365/M63v115.rom")))
  :aliases ("Fujitsu ErgoPro x564" "Fujitsu ErgoPro x565"))

(defpc "686bx" "[i440BX] Gigabyte GA-686BX"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :intel-flash-bxt :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("686bx" "AwardBIOS v4.51PG - Revision F2a (Beta)" (:linear #xC0000 #x40000 "686bx/6BX.F2a"))
         ("pii3100" "AwardBIOS v4.51PG - Revision 5/11/1998 (Amptron PII-3100)" (:linear #xC0000 #x40000 "686bx/31nologo.bin"))
         ("686bx_f1" "AwardBIOS v4.51PG - Revision F1" (:linear #xC0000 #x40000 "686bx/6BX.F1")))
  :aliases ("Amptron PII-3100"))

(defpc "pavilion85xx" "[i440BX] HP Pavilion 85xx"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (49152 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:fdc37mx0x :fdc37b80x :fdc37xxx2 :fdc37c93x-no-nvr) :ics9248-39 :sst-flash-39sf020 :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x06 :video 3 0 0 0) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios (("pavilion85xx" "PhoenixBIOS 4.0 Release 6.0 - Revision 1.07" (:linear #xC0000 #x40000 "pavilion85xx/BIOS.rom"))
         ("pavilion85xx_101" "PhoenixBIOS 4.0 Release 6.0 - Revision 1.01" (:linear #xC0000 #x40000 "pavilion85xx/HP BIOS 1.01.bin")))
  :aliases ("ASUS P2B-VT" "HP 5183-9028" "HP 5184-3913" "HP Harrier"))

(defpc "vectrave6s8" "[i440BX] HP Vectra VE 6/xxx Series 8"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:pc87309 :pcx730x-phoenix-42 :pc87309-pc87309) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "vectrave6s8/HT0108.ROM")))
  :aliases ("FIC VB-609"))

(defpc "rc440bx" "[i440BX] Intel RC440BX (microATX)"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0) :not-cpu (:cpu-pentiumpro :cpu-cyrix3s)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :es1373-onboard
  :devices (:i440bx :piix4e (:fdc37mx0x :fdc37m70x :fdc37xxx7 :fdc37c93x-no-nvr :fdc37xxxx-370) :intel-flash-e28f0xx :lm78-al440lx :cs4297a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x0C :sound 2 0 0 0) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios (("rc440bx" "AMIBIOS 6 (071595) - Revision P14-0020" (:intel #x80000 "rc440bx/P14-0020.BIO" "rc440bx/P14-0020.BI1"))
         ("rc440bx_p08gw" "AMIBIOS 6 (071595) - Revision P08-0018 (Gateway)" (:intel #x80000 "rc440bx/P08-0018.BIO" "rc440bx/P08-0018.BI1"))
         ("rc440bx_p12" "AMIBIOS 6 (071595) - Revision P12-0018" (:intel #x80000 "rc440bx/P12-0018.BIO" "rc440bx/P12-0018.BI1"))
         ("rc440bx_p13" "AMIBIOS 6 (071595) - Revision P13-0019" (:intel #x80000 "rc440bx/P13-0019.BIO" "rc440bx/P13-0019.BI1")))
  :aliases ("Intel Rochester" "Gateway Tolstoy"))

(defpc "se440bx2" "[i440BX] Intel SE440BX-2"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:fdc37mx0x :fdc37m70x :fdc37xxx7 :fdc37c93x-no-nvr :fdc37xxxx-370) :intel-flash-e28f0xx :lm78-al440lx)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0D :normal 1 2 3 4) (#x0E :normal 2 3 4 1) (#x0F :normal 3 4 1 2) (#x10 :normal 4 1 2 3) (#x0C :sound 3 0 0 0) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("se440bx2" "PhoenixBIOS 4.0 Release 6.0 - Revision P17-0024" (:intel #x80000 "se440bx2/P17-0024.BIO" "se440bx2/P17-0024.BI1"))
         ("se440bx2_p04mr" "PhoenixBIOS 4.0 Release 6.0 - Revision P04-0005 (Micron)" (:intel #x80000 "se440bx2/P04-0005.BIO" "se440bx2/P04-0005.BI1"))
         ("se440bx2_p05pb" "PhoenixBIOS 4.0 Release 6.0 - Revision P05-0006 (Packard Bell)" (:intel #x80000 "se440bx2/S21AP05.BIO" "se440bx2/S21AP05.BI1"))
         ("se440bx2_p05" "PhoenixBIOS 4.0 Release 6.0 - Revision P05-0012" (:intel #x80000 "se440bx2/P05-0012.BIO" "se440bx2/P05-0012.BI1"))
         ("se440bx2_p15mr" "PhoenixBIOS 4.0 Release 6.0 - Revision P15-0016 (Micron)" (:intel #x80000 "se440bx2/P15-0016.BIO" "se440bx2/P15-0016.BI1")))
  :aliases ("Intel Seattle 2" "Micron MBD001109-xx" "Packard Bell PB872" "Packard Bell Seattle" "NEC Direction SPB (late)" "NEC Washington" "Quantum3D Quicksilver II"))

(defpc "ms6119" "[i440BX] MSI MS-6119"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :winbond-flash-w29c020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0E :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("ms6119" "AwardBIOS v4.51PG - Revision 2.10" (:linear #xC0000 #x40000 "ms6119/w6119ims.2a0"))
         ("tacoma_172" "AMIBIOS 6 (071595) - Revision 1.72 (Packard Bell Tacoma with logo)" (:linear #xC0000 #x40000 "ms6119/A19P2172.ROM"))
         ("tacoma" "AMIBIOS 6 (071595) - Revision 1.90 (Packard Bell Tacoma)" (:linear #xC0000 #x40000 "ms6119/A19P2190.ROM"))
         ("vig69m" "AwardBIOS v4.51PG - Revision 2.12 (Viglen Vig69M)" (:linear #xC0000 #x40000 "ms6119/vig69m.212"))
         ("lgibmx7g" "AwardBIOS v4.51PG - Revision 3.30b1 (LG IBM Multinet x7G)" (:linear #xC0000 #x40000 "ms6119/ms6119.331")))
  :aliases ("Packard Bell Tacoma" "Viglen Vig69M" "LG IBM Multinet x7G"))

(defpc "ms6147" "[i440BX] MSI MS-6147"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 116666667) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :gameport :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :es1371-onboard
  :devices (:i440bx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :winbond-flash-w29c020 :ct1297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :sound 3 4 1 2) (#x0E :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("ms6147" "AwardBIOS v4.51PG - Revision 1.8" (:linear #xC0000 #x40000 "ms6147/W647MS18.BIN"))
         ("ergoproe368" "AwardBIOS v4.51PG - Revision 1.2 (Fujitsu ErgoPro e368)" (:linear #xC0000 #x40000 "ms6147/W647F412.BIN"))
         ("pbtempest" "AwardBIOS v4.51PG - Revision 2.1 (Packard Bell Tempest)" (:linear #xC0000 #x40000 "ms6147/w647p221.pbc")))
  :aliases ("Packard Bell Tempest" "Fujitsu ErgoPro e368"))

(defpc "p6sba" "[i440BX] Supermicro P6SBA"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :integrated-cpu-lapic :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :intel-flash-bxt :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x0E :normal 3 4 0 0) (#x0D :normal 3 0 0 0) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("p6sba" "AMIBIOS 6 (071595) - Revision R3.1" (:linear #xC0000 #x40000 "p6sba/SBAB21.ROM"))
         ("8000bx" "AwardBIOS v4.60PGA - Revision 05/07/1999 (Leadtek WinFast 8000BX)" (:linear #xC0000 #x40000 "p6sba/leadtek-8000bx-80000507.bin")))
  :aliases ("Leadtek WinFast 8000BX"))

(defpc "s1846" "[i440BX] Tyan Tsunami ATX"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 112121212) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :sound :es1371-onboard
  :devices (:i440bx :piix4e (:pc87309 :pcx730x-ami :pc87309-pc87309) :intel-flash-bxt :ct1297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0F :sound 1 0 0 0) (#x10 :normal 1 2 3 4) (#x11 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x13 :normal 4 1 2 3) (#x14 :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("s1846" "AMIBIOS 6 (071595) - Revision 2.00.04" (:linear #xC0000 #x40000 "s1846/bx46200f.rom"))
         ("tp90" "AMIBIOS 6 (071595) - Revision 2.00.0x (Tulip Vision Line TP90)" (:linear #xC0000 #x40000 "s1846/1846TP90.BIN")))
  :aliases ("Tulip Vision Line TP90" "Tyan S1846"))

(defpc "vei8" "[i440ZX] MiTAC/Trigon 6110Zu"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440zx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:gameport :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i440zx :piix4e (:fdc37mx0x :fdc37m60x :fdc37xxx2 :fdc37xxxx-370) :ics9250-08 :sst-flash-39sf020 :as99127f)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x200)
  :bios (("6110zu" "AwardBIOS v6.00PG - Revision R804" (:linear #xC0000 #x40000 "vei8/r804.bin"))
         ("6110zu0003" "AwardBIOS v6.00PG - Revision 61100003 (beta)" (:linear #xC0000 #x40000 "vei8/61100003.BIN"))
         ("vei8" "AwardBIOS v6.00PG - Revision QHW.10.01 (HP Sherwood-B)" (:linear #xC0000 #x40000 "vei8/QHW1001.BIN")))
  :aliases ("HP Sherwood-B" "HP Vectra VEi8" "HP Brio BA600" "HP Brio BAX"))

(defpc "ms6168" "[i440ZX] MSI MS-6168"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440zx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :voodoo-3-2000-agp-onboard-8m
  :sound :es1373-onboard
  :devices (:i440zx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :intel-flash-bxt :cs4297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :sound 3 4 1 2) (#x0E :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ms6168/w6168ims.130")))
  :aliases ("Packard Bell Bora"))

(defpc "borapro" "[i440ZX] Packard Bell Bora Pro"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440zx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :voodoo-3-2000-agp-onboard-8m
  :sound :es1373-onboard
  :devices (:i440zx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :intel-flash-bxt :cs4297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x14 :sound 3 4 1 2) (#x0E :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "borapro/MS6168V2.50")))
  :aliases ("Packard Bell Bora"))

(defpc "p6f99" "[SiS 5600] Freetech/Flexus P6F99"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :sis-5600 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :es1373-onboard
  :devices (:sis-5600 :it8661f :winbond-flash-w29c020 :ct1297)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0C :sound 2 3 4 1) (#x09 :normal 1 2 3 4) (#x0B :normal 4 1 2 3) (#x0D :normal 3 4 1 2) (#x0F :normal 2 3 4 1) (#x02 :agpbridge))
  :bios ((nil nil (:linear #xC0000 #x40000 "p6f99/99-8.BIN"))))

(defpc "m747" "[SiS 5600] PC Chips M747"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :sis-5600 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:gameport :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5600 :it8661f :winbond-flash-w29c020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x09 :normal 1 2 3 4) (#x0B :normal 4 1 2 3) (#x0D :normal 3 4 1 2) (#x02 :agpbridge))
  :bios ((nil nil (:linear #xC0000 #x40000 "m747/990521.rom"))))

(defpc "m748mr" "[SiS 620] PC Chips M748MR"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :sis-620 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:video :gameport :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :sis6306-onboard
  :sound :cmi8338-onboard
  :devices (:sis-620 :it8661f :winbond-flash-w29c020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0F :sound 2 0 0 0) (#x10 :modem 3 0 0 0) (#x09 :normal 1 2 3 4) (#x0B :normal 4 1 2 3) (#x0D :normal 3 4 1 2) (#x02 :agpbridge))
  :bios (("m748mr" "AMIBIOS 6 (071595) - Revision 07/02/1999S" (:linear #xC0000 #x40000 "m748mr/990702s.rom"))
         ("m748mr_0125" "AMIBIOS 6 (071595) - Revision 01/25/1999S" (:linear #xC0000 #x40000 "m748mr/01251999s.bin"))
         ("m748mr_0223" "AMIBIOS 6 (071595) - Revision 02/23/1999S" (:linear #xC0000 #x40000 "m748mr/990223s.rom"))))

(defpc "atc6310bxii" "[SMSC VictoryBX-66] A-Trend ATC6310BXII"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :smsc-victorybx-66 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :slc90e66 (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "atc6310bxii/6310s102.bin"))))

(defpc "ficka6130" "[VIA Apollo Pro] FIC KA-6130"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :ess-solo1-onboard
  :devices (:via-apro :via-vt82c596a (:w83877 :w83877tf :w83877-3f0) :sst-flash-29ee020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 0 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ficka6130/qa4163.bin"))))

(defpc "p3v133" "[VIA Apollo Pro 133] ASUS P3V133"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro-133 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-apro133 (:via-vt82c596b :via-pipc-no-kbc) (:w83977 :w83977ef :w83977-ami :w83977-no-nvr :w83977-panswout-pwrbtn) :ics9248-39 :sst-flash-39sf020 :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x04 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x0E :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios (("p3v133" "Award Medallion BIOS v6.0 - Revision 1002" (:linear #xC0000 #x40000 "p3v133/p3v13302.awd"))
         ("p3v133_1001a" "Award Medallion BIOS v6.0 - Revision 1001a" (:linear #xC0000 #x40000 "p3v133/p3v133a1.awd"))
         ("p3v133_1003b002" "Award Medallion BIOS v6.0 - Revision 1003 Beta 002" (:linear #xC0000 #x40000 "p3v133/1003.002"))
         ("p3v133_hp018" "Award Medallion BIOS v6.0 - Revision 0.18 (HP NetServer E200)" (:linear #xC0000 #x40000 "p3v133/SST39SF020A-01.BIN")))
  :aliases ("HP NetServer E200" "HP Eagle 2"))

(defpc "ms6199va" "[VIA Apollo Pro 133] MSI MS-6199VA"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 155000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro-133 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :es1373-onboard
  :devices (:via-apro133a (:via-vt82c596b :via-pipc-no-kbc) (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :winbond-flash-w29c020 :w83782d :w83971d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 3 4) (#x0C :sound 3 4 1 2) (#x0E :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x13 :normal 2 1 4 3) (#x14 :normal 2 1 4 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x200)
  :bios (("ms6199va" "AwardBIOS v4.51PG - Revision 3.5" (:linear #xC0000 #x40000 "ms6199va/w6199vms.350"))
         ("ms6199va_200" "AwardBIOS v4.51PG - Revision 2.0 (Compaq ProSignia/Deskpro 693A)" (:linear #xC0000 #x40000 "ms6199va/W6199VC8.BIN"))
         ("ms6199va_200p" "AwardBIOS v4.51PG - Revision 2.0 (Compaq ProSignia/Deskpro 693A) [Patched for larger drives]" (:linear #xC0000 #x40000 "ms6199va/W6199VC8.PCD"))
         ("ms6199va_370" "AwardBIOS v4.51PG - Revision 3.7 (Packard Bell Phoenix)" (:linear #xC0000 #x40000 "ms6199va/w6199VP2.370")))
  :aliases ("Packard Bell Phoenix" "Compaq ProSignia 693A" "Compaq Deskpro 693A"))

(defpc "p3v4x" "[VIA Apollo Pro 133A] ASUS P3V4X"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (1.5 8.0) :not-cpu (:cpu-pentiumpro)
  :chipset :via-apollo-pro-133a :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 3145728 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-apro133a (:via-vt82c596b :via-pipc-no-kbc) (:w83977 :w83977ef :w83977-ami :w83977-no-nvr :w83977-panswout-pwrbtn) :ics9250-18 :sst-flash-39sf020 :as99127f)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x04 :southbridge 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x0E :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x400)
  :bios ((nil nil (:linear #xC0000 #x40000 "p3v4x/1006.004"))))

(defpc "gt694va" "[VIA Apollo Pro 133A] BCM GT694VA"
  :type :slot1 :cpu (:slot1)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro-133a :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 3145728 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc (:kbc-at :kbc-ven-ami #x4800) :kbc-p1 #xCF0
  :sound :es1373-onboard
  :devices (:via-apro133a :via-vt82c596b (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020 :w83782d :cs4297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 3 4) (#x0D :sound 4 1 2 3) (#x0F :normal 3 4 1 2) (#x11 :normal 2 3 4 1) (#x13 :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x400)
  :bios ((nil nil (:linear #xC0000 #x40000 "gt694va/21071100.bin"))))

(defpc "fw6400gx" "[i440GX] Freeway FW-6400GX"
  :type :slot1-2 :cpu (:slot1 :slot2)
  :clock (66666667 150000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440gx :bus (:ps2-ports :pci :usb :agp)
  :ram (16384 1835008 16384) :nvram 512
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i440gx :piix4e (:pc87309 :pcx730x-15c :pcx730x-ami :pc87309-pc87309) :ics9250-08 :sst-flash-29ee020 :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 0 4) (#x0A :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0C :normal 3 4 1 2) (#x0D :normal 4 1 2 3) (#x0E :normal 4 1 2 3) (#x0F :normal 4 1 2 3) (#x01 :agpbridge 1 2 0 0))
  :spd (:spd-type-sdram #xF #x200)
  :bios ((nil nil (:linear #xC0000 #x40000 "fw6400gx/FWGX1211.ROM")))
  :aliases ("A-Trend ATC-6400"))

(defpc "m726mrt" "[ALi ALADDiN-PRO II] PC Chips M726MRT"
  :type :slot1-370 :cpu (:slot1 :socket370)
  :clock (66666667 112121212) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :ali-aladdin-pro-ii :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cmi8738-onboard
  :devices (:ali1621 :ali1543c :sst-flash-29ee010)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x01 :agpbridge 1 2 0 0) (#x07 :southbridge 1 2 3 4) (#x0F :southbridge-ide 1 2 3 4) (#x03 :southbridge-pmu 1 2 3 4) (#x02 :southbridge-usb 1 2 3 4) (#x0C :sound 2 3 0 0) (#x0E :normal 4 1 2 3) (#x10 :normal 3 4 1 2) (#x12 :normal 2 3 4 1))
  :spd (:spd-type-sdram #x7 #x200)
  :bios (("m726mrt_1204" "AMIBIOS 6 (071595) - Revision 12/04/1999 S" (:linear #xE0000 #x20000 "m726mrt/991204S.ROM"))
         ("m726mrt_0816" "AMIBIOS 6 (071595) - Revision 08/16/1999 S" (:linear #xE0000 #x20000 "m726mrt/990816s.rom"))))

(defpc "prosignias31x_bx" "[i440BX] ECS P6BXT-A+"
  :type :slot1-370 :cpu (:slot1 :socket370)
  :clock (66666667 124242424) :millivolts (1300 3500) :multiplier (1.5 8.0) :not-cpu (:cpu-pentiumpro)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cmi8738-onboard
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :winbond-flash-w29c020 :gl520sm-2d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3) (#x0D :sound 4 3 2 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("p6bxt" "AwardBIOS v4.51PG - Revision 5.6" (:linear #xC0000 #x40000 "prosignias31x_bx/p6bxt-a-56-6990cdf1659c7829277668.bin"))
         ("p6bxt_53" "AwardBIOS v4.51PG - Revision 5.3" (:linear #xC0000 #x40000 "prosignias31x_bx/bxt53s.BIN"))
         ("prosignias31x_bx" "AwardBIOS v4.51PG - Revision 5.5 (Compaq ProSignia/Deskpro 440BX)" (:linear #xC0000 #x40000 "prosignias31x_bx/p6bxt-ap-092600.bin")))
  :aliases ("Compaq ProSignia 440BX" "Compaq Deskpro 440BX"))

(defpc "s1857" "[i440BX] Tyan Trinity 371"
  :type :slot1-370 :cpu (:slot1 :socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :es1373-onboard
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :intel-flash-bxt :cs4297)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0F :sound 1 0 0 0) (#x10 :normal 1 2 3 4) (#x11 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x13 :normal 4 1 2 3) (#x14 :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "s1857/BX57200A.ROM")))
  :aliases ("Tyan S1857"))

(defpc "p6bat" "[VIA Apollo Pro 133] ECS P6BAT-A+"
  :type :slot1-370 :cpu (:slot1 :socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro-133 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cmi8738-onboard
  :devices (:via-apro133 (:via-vt82c596b :via-pipc-no-kbc) (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020 :gl520sm-2d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3) (#x0D :sound 4 3 2 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "p6bat/bata+56.BIN")))
  :aliases ("Matsonic MS-7112C"))

(defpc "6gxu" "[i440GX] Gigabyte GA-6GXU"
  :type :slot2 :cpu (:slot2)
  :clock (100000000 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440gx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (16384 2097152 16384) :nvram 512
  :flags (:apm :acpi :ide-pri :ide-sec :scsi :usb)
  :kbc-p1 #xCF0
  :scsi :aic7890-pci
  :devices (:i440gx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020 :w83782d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge 1 2 3 4) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :scsi 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x200)
  :bios ((nil nil (:linear #xC0000 #x40000 "6gxu/6gxu.f1c"))))

(defpc "s2dge" "[i440GX] Supermicro S2DGU/DGE"
  :type :slot2 :cpu (:slot2)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440gx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (16384 2097152 16384) :nvram 512
  :flags (:apm :acpi :ide-pri :ide-sec :scsi :usb)
  :kbc-p1 #xCF0
  :scsi :aic7890-pci
  :devices (:i440gx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :intel-flash-bxt (:ioapic-validated-up :ioapic-topology-up-apic-default :ioapic-post-trigger-ami) :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge) (#x0D :normal 3 4 1 2) (#x0E :scsi 1 2 3 4) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x01 :agpbridge 2 3 0 0))
  :spd (:spd-type-sdram #xF #x200)
  :bios (("s2dge_rev16" "AMIBIOS 6 (063100) - Revision 1.6" (:linear #xC0000 #x40000 "s2dge/2gu2241.rom"))
         ("s2dge" "AMIBIOS 6 (063100) - Revision 1.0" (:linear #xC0000 #x40000 "s2dge/2gu7301.rom")))
  :aliases ("Supermicro S2DGE" "Supermicro S2DGU"))

(defpc "s370slm" "[i440LX] Supermicro 370SLM"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 83333333) :millivolts (1800 3500) :multiplier (-1 -1)
  :chipset :intel-440lx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440lx :piix4e (:w83977 :w83977tf :w83977-ami :w83977-no-nvr) :intel-flash-bxt :w83781d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x12 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "s370slm/3LM1202.rom"))))

(defpc "awo671r" "[i440BX] AEWIN AW-O671R"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :chips-69000-onboard
  :sound :ess-solo1-onboard
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) (:w83977 :w83977ef :w83977-no-nvr) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :sound 4 1 2 3) (#x0D :video 2 3 4 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "awo671r/a08139c.bin")))
  :aliases ("AEWIN AW-O671I"))

(defpc "ambx133" "[i440BX] AmazePC AM-BX133"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020 :gl518sm-2d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3) (#x0D :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "ambx133/mkbx2vg2.bin"))))

(defpc "cubx" "[i440BX] ASUS CUBX"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :ide-ter :ide-qua :usb)
  :kbc-p1 #xCF0
  :ide :ide-cmd648-ter-qua-onboard
  :devices (:i440bx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr :w83977-panswout-lid) :ics9250-08 :sst-flash-39sf020 :as99127f)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x04 :southbridge 1 2 3 4) (#x07 :ide 2 3 4 1) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x0D :normal 4 1 2 3) (#x0E :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "cubx/1008cu.004"))))

(defpc "em440" "[i440BX] RadiSys Endura EM440"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 100000000) :millivolts (1300 3500) :multiplier (1.5 8.0) :not-cpu (:cpu-cyrix3s)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (32768 524288 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #x44F0
  :devices (:i440bx :piix4e (:pc87309 :pcx730x-15c :pcx730x-ami :pc87309-pc87309) :micron-flash-x00-t)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :video 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x10 :normal 4 1 2 3) (#x12 :normal 3 4 1 2) (#x14 :normal 2 3 4 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios (("em440" "PhoenixBIOS 4.0 Release 6.0 - Revision 1.04A" (:linear #xC0000 #x40000 "em440/BIOS256K.ROM"))
         ("em440_103b" "PhoenixBIOS 4.0 Release 6.0 - Revision 1.03B" (:linear #x80000 #x80000 "em440/BIOS512K.ROM"))))

(defpc "acerv66ma" "[i440ZX] Acer V66MA"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440zx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :ess-solo1-onboard
  :devices (:i440zx :piix4e (:fdc37mx0x :fdc37m70x :fdc37xxx7 :fdc37c93x-no-nvr) (:winbond-flash-w29c020 :sst-force-128))
  :pci-config :type-1
  :pci-slots ((#x07 :southbridge 1 2 3 4) (#x0B :sound 3 0 0 0) (#x01 :agpbridge 1 2 3 4) (#x00 :northbridge) (#x10 :normal 1 2 3 4) (#x0D :normal 2 3 4 1) (#x0E :normal 3 4 1 2))
  :spd (:spd-type-sdram #x3 #x80)
  :bios ((nil nil (:linear #xC0000 #x40000 "acerv66ma/acerv66ma.bin")))
  :aliases ("Acer AcerPower 6200"))

(defpc "bl440zx" "[i440ZX] Intel BL440ZX"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 66666667) :millivolts (1800 3500) :multiplier (1.5 8.0) :not-cpu (:cpu-cyrix3s)
  :chipset :intel-440zx :bus (:ps2-ports :pci :usb :agp)
  :ram (16384 524288 8192) :nvram 256
  :flags (:video :sound :nic-pri :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :mach64ragepro-onboard
  :sound :es1373-onboard
  :net :i82559c-onboard
  :devices (:i440zx :piix4e (:fdc37mx0x :fdc37b80x :fdc37xxx7 :fdc37c93x-no-nvr :fdc37xxxx-370) :intel-flash-bxt :cs4297a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x0E :normal 4 1 2 3) (#x10 :normal 3 4 1 2) (#x12 :normal 2 3 4 1) (#x14 :normal 1 2 3 4) (#x06 :network 4 0 0 0) (#x0C :sound 2 0 0 0) (#x07 :southbridge 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:intel #x40000 "bl440zx/P05-0012.BIO" "bl440zx/P05-0012.BBO")))
  :aliases ("Intel Bali"))

(defpc "63a1" "[i440ZX] Soltek SL-63A1"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :intel-440zx :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440zx :piix4e (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x08 :normal 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "63a1/63a-q3.bin")))
  :aliases ("Soltek SL-63A" "Magic-Pro MP-6ZX"))

(defpc "7sbb" "[SiS 600] Soyo SY-7SBB"
  :type :socket370 :cpu (:socket370)
  :clock (60000000 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :sis-5600 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:sis-5600 :it8661f :sst-flash-29ee020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x11 :normal 3 4 1 2) (#x02 :agpbridge 1 2 3 4))
  :bios ((nil nil (:linear #xC0000 #x40000 "7sbb/sbb12aa2.bin"))))

(defpc "me99" "[SiS 620] ASUS ME-99"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :sis-620 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :video :sis6306-onboard
  :sound :ess-solo1-onboard
  :devices (:sis-620 (:w83877 :w83877tf :w83877-3f0) :sst-flash-29ee020)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x06 :sound 4 1 2 3) (#x08 :normal 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x0C :normal 1 2 3 4) (#x02 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x200)
  :bios (("me99" "AwardBIOS v6.0 - Revision 1007 Beta 002" (:linear #xC0000 #x40000 "me99/1007.002"))
         ("me99_1004" "AwardBIOS v6.0 - Revision 1004" (:linear #xC0000 #x40000 "me99/ME9I1004.AWD"))
         ("me99_1004a" "AwardBIOS v6.0 - Revision 1004.A" (:linear #xC0000 #x40000 "me99/me91004a.awd"))))

(defpc "in620" "[SiS 620] BCM IN620"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (3.5 6.5) :not-cpu (:cpu-cyrix3s)
  :chipset :sis-620 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:video :sound :apm :acpi :agp-internal :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0 :gpio-acpi #x10
  :video :sis6306-onboard
  :sound :ess-solo1-onboard
  :devices (:sis-620 (:w83877 :w83877tf :w83877-3f0) :amd-flash-29f002nbt)
  :pci-config :type-1flag-trc-controls-cpurst
  :pci-slots ((#x00 :northbridge) (#x01 :southbridge) (#x02 :agpbridge 1 2 3 4) (#x09 :sound 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0D :normal 3 4 1 2) (#x0F :normal 4 1 2 3) (#x11 :normal 3 4 1 2))
  :spd (:spd-type-sdram #x3 #x200)
  :bios (("in620_108" "AwardBIOS v4.51PG - Revision 1.08 (Packard Bell)" (:linear #xC0000 #x40000 "in620/724108.bin"))
         ("in620_100" "AwardBIOS v4.51PG - Revision 1.00" (:linear #xC0000 #x40000 "in620/102100.BIN"))
         ("in620_120" "AwardBIOS v4.51PG - Revision 1.20 (Monorail)" (:linear #xC0000 #x40000 "in620/b620370.120")))
  :aliases ("GVC DR724" "Packard Bell Skye" "Packard Bell PB1030" "Monorail PC6200" "MODULAR CIRCUIT TECHNOLOGY MCT-C204"))

(defpc "atc7020bxii" "[SMSC VictoryBX-66] A-Trend ATC7020BXII"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :smsc-victorybx-66 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:i440bx :slc90e66 (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0A :normal 1 2 3 4) (#x0B :normal 2 3 4 1) (#x0C :normal 3 4 1 2) (#x0D :normal 4 1 2 3) (#x0E :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "atc7020bxii/7020s102.bin"))))

(defpc "m773" "[SMSC VictoryBX-66] PC Chips M773"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :smsc-victorybx-66 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 524288 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cmi8738-onboard
  :devices (:i440bx :slc90e66 :it8671f :sst-flash-39sf020 :gl520sm-2d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0C :sound 4 3 0 0) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0D :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x3 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "m773/010504s.rom")))
  :aliases ("PC Chips M773MR"))

(defpc "vim863s" "[VIA Apollo Pro] PC Partner VIM863S"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 100000000) :millivolts (1800 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 786432 8192) :nvram 256
  :flags (:sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :sb-vibra16xv-onboard
  :devices (:via-apro :via-vt82c586b (:fdc37c669 #x0) :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 0 0) (#x0F :normal 1 2 3 4) (#x10 :normal 2 3 4 1) (#x13 :normal 3 4 1 2) (#x14 :normal 4 1 2 3) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "vim863s/V0218SAG.BIN"))))

(defpc "p6bap" "[VIA Apollo Pro 133] ECS P6BAP-A+"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro-133 :bus (:isa :isa16 :ps2-ports :pci :usb :agp)
  :ram (8192 1572864 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cmi8738-onboard
  :devices (:via-apro133a (:via-vt82c596b :via-pipc-no-kbc) (:w83977 :w83977ef :w83977-ami :w83977-no-nvr) :sst-flash-39sf020 :gl520sm-2d)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3) (#x0D :sound 4 3 2 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "p6bap/bapa14a.BIN")))
  :aliases ("Matsonic MS-7117C"))

(defpc "6via90ap" "[VIA Apollo Pro 133A] Acorp 6VIA90AP"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (-1 -1)
  :chipset :via-apollo-pro-133a :bus (:isa :isa16 :ps2-ports :pci :usb :agp :ac97)
  :ram (16384 3145728 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :alc100
  :devices (:via-apro133a :via-vt82c686b :ics9250-18 :sst-flash-39sf020)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 2 3 4 1) (#x0B :normal 3 4 1 2) (#x0C :normal 4 1 2 3) (#x0D :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x400)
  :bios ((nil nil (:linear #xC0000 #x40000 "6via90ap/90ap10.bin"))))

(defpc "cuv4xls" "[VIA Apollo Pro 133A] ASUS CUV4X-LS"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (1.5 8.0)
  :chipset :via-apollo-pro-133a :bus (:ps2-ports :pci :usb :agp :ac97)
  :ram (16384 3145728 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :cmi8738-onboard
  :devices (:via-apro133a :via-vt82c686b :ics9250-18 :sst-flash-39sf020 :as99127f)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x04 :southbridge 4 1 2 3) (#x05 :sound 3 0 0 0) (#x06 :normal 3 4 1 2) (#x07 :normal 2 3 0 0) (#x08 :normal 1 2 3 4) (#x09 :normal 4 1 2 3) (#x0A :normal 3 4 1 2) (#x0B :normal 2 3 4 1) (#x14 :normal 4 0 0 0) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #xF #x400)
  :bios ((nil nil (:linear #xC0000 #x40000 "cuv4xls/1005LS.001"))))

(defpc "cairo5" "[VIA Apollo Pro 133A] MSI MS-6309"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (-1 -1)
  :chipset :via-apollo-pro-133a :bus (:isa :isa16 :ps2-ports :pci :usb :agp :ac97)
  :ram (16384 3145728 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :devices (:via-apro133a :via-vt82c686a :winbond-flash-w29c020 (:ioapic-validated-up :ioapic-topology-up-apic-default :ioapic-variant-via))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0E :normal 1 2 3 0) (#x0F :normal 2 3 0 1) (#x10 :normal 3 0 1 2) (#x11 :normal 0 1 2 3) (#x12 :normal 2 3 4 1) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x400)
  :bios (("ms6309" "AMIBIOS 6 (071595) - Revision 1.9" (:linear #xC0000 #x40000 "cairo5/a6309vms.190"))
         ("ms6309_15" "AMIBIOS 6 (071595) - Revision 1.5" (:linear #xC0000 #x40000 "cairo5/a6309vms.150"))
         ("cairo5" "PhoenixBIOS 4.0 Release 6.0 - Revision 08BV (Samsung)" (:linear #xC0000 #x40000 "cairo5/08BV.BIN")))
  :aliases ("Samsung 694A-25A" "Samsung CAIRO-5"))

(defpc "ms6318" "[VIA Apollo Pro 133A] MSI MS-6318"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 150000000) :millivolts (1300 3500) :multiplier (-1 -1)
  :chipset :via-apollo-pro-133a :bus (:isa :isa16 :ps2-ports :pci :usb :agp :ac97)
  :ram (16384 2097152 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :ct5880-onboard
  :devices (:via-apro133a :via-vt82c686b :sst-flash-39sf020 (:ioapic-validated-up :ioapic-topology-up-apic-default :ioapic-variant-via) :vt1611a)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x0C :sound 3 4 1 2) (#x0E :normal 1 2 3 4) (#x0F :normal 2 3 4 1) (#x10 :normal 3 4 1 2) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x400)
  :bios (("ms6318" "AwardBIOS v6.00PG - Revision 1.2" (:linear #xC0000 #x40000 "ms6318/w6318vms.120"))
         ("ms6318_110" "AwardBIOS v6.00PG - Revision 1.1" (:linear #xC0000 #x40000 "ms6318/w6318vms.110"))
         ("ms6318_715" "AwardBIOS v6.00PG - Revision 7.1B5E (Elonex OEM)" (:linear #xC0000 #x40000 "ms6318/w6318ve1.715"))
         ("ms6318_109" "AwardBIOS v6.00PG - Revision 1.0B9 (Fujitsu-Siemens OEM)" (:linear #xC0000 #x40000 "ms6318/ms-6318-ver5.bin"))
         ("ms6318_180" "AwardBIOS v6.00PG - Revision 1.8 (HP Pavilion A7xx)" (:linear #xC0000 #x40000 "ms6318/med2000v2.bin"))
         ("ms6318_190" "AwardBIOS v6.00PG - Revision 1.9 (HP Pavilion A8xx)" (:linear #xC0000 #x40000 "ms6318/med2000.bin"))
         ("ms6318_202" "AwardBIOS v6.00PG - Revision 2.02 (HP Medion 2000A)" (:linear #xC0000 #x40000 "ms6318/ms6318hp.bin"))
         ("ms6318_130" "AwardBIOS v6.00PG - Revision 1.3 (Medion MED 2000)" (:linear #xC0000 #x40000 "ms6318/ms6318.bin"))
         ("ms6318_751" "AwardBIOS v6.00PG - Revision 7.51 (Medion MD6318)" (:linear #xC0000 #x40000 "ms6318/bios.rom")))
  :aliases ("HP Pavilion A7xx" "HP Pavilion A8xx" "HP Medion 2000A" "Medion MED 2000"))

(defpc "m790mr" "[VIA Apollo Pro 133A] PC Chips M790MR"
  :type :socket370 :cpu (:socket370)
  :clock (66666667 133333333) :millivolts (1300 3500) :multiplier (-1 -1)
  :chipset :via-apollo-pro-133a :bus (:ps2-ports :pci :usb :agp :ac97)
  :ram (16384 1572864 8192) :nvram 256
  :flags (:gameport :sound :apm :acpi :ide-pri :ide-sec :usb)
  :kbc-p1 #xCF0
  :sound :vt1611a
  :devices (:via-apro133a :via-vt82c686a :sst-flash-39sf020 (:ioapic-validated-up :ioapic-topology-up-apic-default :ioapic-post-trigger-ami :ioapic-variant-via))
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 1 2 3 4) (#x09 :normal 2 3 4 1) (#x0A :normal 3 4 1 2) (#x0B :normal 4 1 2 3) (#x0C :normal 1 2 3 4) (#x01 :agpbridge 1 2 3 4))
  :spd (:spd-type-sdram #x7 #x400)
  :bios ((nil nil (:linear #xC0000 #x40000 "m790mr/010914s.rom")))
  :aliases ("PC Chips M790" "ECS D6VAA" "PC Ware V694D" "Totem TM-VA370EB"))

(defpc "vpc2007" "[i440BX] Microsoft Virtual PC 2007"
  :type :misc :cpu (:slot1)
  :clock (0 66666667) :not-cpu (:cpu-pentiumpro :cpu-pentium2 :cpu-cyrix3s)
  :chipset :intel-440bx :bus (:isa :isa16 :ps2-ports :pci)
  :ram (8192 1048576 8192) :nvram 256
  :flags (:apm :acpi :ide-pri :ide-sec)
  :kbc-p1 #xCF0
  :devices (:i440bx-no-agp (:piix4e :piix4-no-usb) (:w83977 :w83977f :w83977-370 :w83977-ami :w83977-no-nvr) :intel-flash-bxt)
  :pci-config :type-1
  :pci-slots ((#x00 :northbridge) (#x07 :southbridge 0 0 0 4) (#x08 :normal 1 2 3 4) (#x09 :normal 1 2 3 4) (#x0A :normal 1 2 3 4) (#x0B :normal 1 2 3 4) (#x0C :normal 1 2 3 4) (#x0D :normal 1 2 3 4) (#x0E :normal 1 2 3 4) (#x0F :normal 1 2 3 4))
  :spd (:spd-type-sdram #xF #x100)
  :bios ((nil nil (:linear #xC0000 #x40000 "vpc2007/13500.bin"))))
