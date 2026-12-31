# SPDX-License-Identifier: GPL-3.0-or-later
# A ctil on Windows reserves 32 MiB of stack, with every compiler: the default is 1 MiB, and 8 MiB overflows
# during deep recursive lowering (nx gpu=dx12, SPU FREST tree-cover searches).
function(ctil_win_stack name)
    set(bytes 33554432)
    if(MSVC)
        target_link_options(${name} PRIVATE /STACK:${bytes})
    else()
        target_link_options(${name} PRIVATE -Wl,--stack,${bytes})
    endif()
endfunction()
