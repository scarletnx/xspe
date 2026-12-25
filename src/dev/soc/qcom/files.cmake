# SPDX-License-Identifier: GPL-3.0-or-later
# Qualcomm Snapdragon SM8975 (Hawi) SoC peripheral blocks (:dev.soc.qcom):
# GICv3.1/ESPI (over dev.irq.gic), QTimer, RPMh RSC + PDC, TLMM (over dev.io.gpio),
# QUPv3 GENI SE (over dev.io.serial), APPS/GPU SMMU, Adreno KGSL/GMU, UFSHCI (over
# dev.storage.blk), PCIe RC (over dev.bus.pci), IPCC/GLINK mailbox, and composed qcom-soc.
list(APPEND XSPE_LISP
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gicv3.lisp
    ${CMAKE_CURRENT_LIST_DIR}/qtimer.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rpmh.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tlmm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/geni.lisp
    ${CMAKE_CURRENT_LIST_DIR}/smmu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/kgsl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ufs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pcie.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ipcc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp)
