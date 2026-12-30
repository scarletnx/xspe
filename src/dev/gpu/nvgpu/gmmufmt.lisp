;;;; gmmufmt.lisp - the format of the GM20B GMMU's page tables, whoever writes them: the kit, or a driver in the guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Two levels over 40 bits of address: a page directory whose entry is dual
;;;; (a table of small pages and one of big pages for the same range), and
;;;; the page tables. The entries' bits are nvgpu's hw_gmmu_gm20b.h ([NVGPU],
;;;; gen/gmmu.lisp, tools/isagen/mx.lisp --gmmu); nouveau's GM200 and GM20B
;;;; code ([NOUVEAU-VMM], vmmgf100.c, vmmgm200.c, vmmgm20b.c) writes the same
;;;; bits, and gives the index bits of each level for each big page size (its
;;;; desc tables: a directory of 2^13 entries over 2^15 small or 2^10 big
;;;; pages with 128 KiB pages, 2^14 over 2^14 or 2^10 with 64 KiB pages). The
;;;; walk reads the big page's entry first: nouveau writes an invalid big
;;;; entry with PRIV set to tell the MMU to ignore the small entries under it
;;;; (vmmgk104.c, gk104_vmm_lpt_invalid), so the MMU reads the big entry
;;;; before the small ones.
;;;;
;;;; BIG-SIZE, bits 3:2 of the directory's entry, says how much of the big
;;;; pages' table there is: 0 the whole, 1 a half, 2 a quarter, 3 an eighth
;;;; ([NVMMU-GM107], NV_MMU_PDE_SIZE, the same entry). nvgpu's header names
;;;; the field, gives it no mask and has the value 0 alone, so the generated
;;;; entry lacks it.
;;;;
;;;; The walk does not know that PRIV of an invalid big entry: it reads the
;;;; small entry there. A table that has both would show a page that the MMU
;;;; faults on.
;;;;
;;;; It needs core alone: the kit's own tables (mmu.lisp), and the readers of
;;;; a guest's (src/dev/soc/tegra/gm20b.lisp, src/sys/nx/gpuchan), take it.

(in-package :dev.gpu.nvgpu)

;; The classes of the generated fields. The tables and the pages are in
;; system memory, not coherent, as nvgpu maps them on a Tegra *(unverified)*.
(defptfmt gm20b-gmmu-64k
  :va-bits 40 :entry-bytes 8 :order :le
  :page-sizes ((:small 12) (:big 16))
  :walk-order (:big :small)
  :levels ((:pd :entry gm20b-pde :index (39 26))
           (:pt :entry gm20b-pte :index ((:small 25 12) (:big 25 16))))
  :classes ((gm20b-pde (aperture-big :present :page :big :set :sys-mem-ncoh)
                       (address-big-sys :next :page :big :shift 12)
                       (big-size 3 2 :size :page :big)
                       (vol-big :attr :page :big)
                       (aperture-small :present :page :small :set :sys-mem-ncoh)
                       (address-small-sys :next :page :small :shift 12)
                       (vol-small :attr :page :small))
            (gm20b-pte (valid :present)
                       (privilege :perm :denies (:user))
                       (read-only :perm :denies (:write))
                       (write-disable :perm :denies (:write))
                       (read-disable :perm :denies (:read))
                       (address-sys :target :shift 12)
                       (aperture :attr :default :sys-mem-ncoh)
                       (kind :attr)))
  :sparse-attrs (kind))

(defptfmt gm20b-gmmu-128k
  :like gm20b-gmmu-64k
  :page-sizes ((:small 12) (:big 17))
  :levels ((:pd :entry gm20b-pde :index (39 27))
           (:pt :entry gm20b-pte :index ((:small 26 12) (:big 26 17)))))
