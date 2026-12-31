# SPDX-License-Identifier: GPL-3.0-or-later
# cmake -DCMD=... -DOUT=file -P solve.cmake: CMD's output is OUT, once it has ended well
execute_process(COMMAND ${CMD} OUTPUT_FILE ${OUT}.new RESULT_VARIABLE r)
if(NOT r EQUAL 0)
    file(REMOVE ${OUT}.new)
    message(FATAL_ERROR "MOP-SOLVE ended with ${r}")
endif()
file(RENAME ${OUT}.new ${OUT})
