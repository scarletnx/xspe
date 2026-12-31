# SPDX-License-Identifier: GPL-3.0-or-later
# The hardware monitors (src/dev/misc/hwmon), in every build. dev_hwmon evaluates tests/dev/misc/hwmon/hwmon.lisp.
set(xspe_hwmon_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/dev/files.cmake)
include(${PROJECT_SOURCE_DIR}/src/dev/misc/hwmon/files.cmake)
set(xspe_hwmon_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_hwmon_saved})
xspe_eval_test(dev_hwmon ${XSPE_CORE} ${XSPE_LIB} ${xspe_hwmon_files} ${CMAKE_CURRENT_LIST_DIR}/hwmon.lisp)
