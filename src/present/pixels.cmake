# the machine's pictures and primitives from its own rules (XSPE_MACHINE_PIXELS), for this GPU host, right before the
# machine's entry (cmake/kit.cmake, tools/ci/check-machines.py): the files, and the rules whose nodes they need. Included
# once the machine's files.cmake was read, which may set the rules by a switch (src/sys/n64)
set(XSPE_PIXEL_FILES)
set(XSPE_PIXEL_RULES)
if(XSPE_MACHINE_PIXELS AND XSPE_GPU_HAS_RASTER)
    set(XSPE_PIXEL_FILES ${XSPE_CORE_GRVPIXEL} ${CMAKE_CURRENT_LIST_DIR}/pixelpicture.lisp
        ${CMAKE_CURRENT_LIST_DIR}/pixeldraws.lisp ${CMAKE_CURRENT_LIST_DIR}/pixelbatch.lisp)
    set(XSPE_PIXEL_RULES ${XSPE_MACHINE_PIXELS})
elseif(XSPE_MACHINE_PIXELS AND XSPE_GPU_HAS_PIXELS AND XSPE_MACHINE_PICTURES)
    set(XSPE_PIXEL_FILES ${XSPE_CORE_GRVPIXEL} ${XSPE_PRESENT_RSX_PIXELS} ${CMAKE_CURRENT_LIST_DIR}/pixelpicture.lisp
        ${CMAKE_CURRENT_LIST_DIR}/nopixeldraws.lisp)
    set(XSPE_PIXEL_RULES ${XSPE_MACHINE_PIXELS})
elseif(XSPE_MACHINE_PIXELS)
    set(XSPE_PIXEL_FILES ${CMAKE_CURRENT_LIST_DIR}/nopixelpicture.lisp ${CMAKE_CURRENT_LIST_DIR}/nopixeldraws.lisp)
endif()
