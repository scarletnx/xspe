# SPDX-License-Identifier: GPL-3.0-or-later
# Qualcomm Snapdragon ARM64 machine files in load order: package, subscribed :machine
# revisions, model accessors, board state/loader, bus map, and execution loop.
if(NOT DEFINED XSPE_QCOM_MODEL_FILES)
    xspe_machine_revisions(qcom ${CMAKE_CURRENT_LIST_DIR} sm8975)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_QCOM_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/model.lisp
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
