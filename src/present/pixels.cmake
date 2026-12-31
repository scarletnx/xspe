# the machine's pictures and primitives from its own rules (XSPE_MACHINE_PIXELS), for this GPU host, right before the
# machine's entry (cmake/kit.cmake, tools/ci/check-machines.py): the files, and the rules whose nodes they need. Included
# once the machine's files.cmake was read, which may set the rules by a switch (src/sys/n64)
set(XSPE_PIXEL_FILES)
set(XSPE_PIXEL_RULES)
# On sw and adreno the raster calls are the graph interpreter's (swgrvraster.lisp), and the processor makes the same picture
# from the same rules, compiled (src/lib/picrows.lisp), in about a fiftieth of the instructions: it does. The calls stay
# where the platform's SPUs run the graphs (src/os/lv2/swspu.lisp), and for a machine whose rules are not its picture alone
# (more than one set of them, or XSPE_MACHINE_PICTURES OFF): its primitives go through them too (#6381).
set(xspe_pixels_interp OFF)
list(LENGTH XSPE_MACHINE_PIXELS xspe_pixels_sets)
if(XSPE_GPU MATCHES "^(sw|adreno)$" AND NOT XSPE_HOST_HAS_SPU AND XSPE_MACHINE_PICTURES AND xspe_pixels_sets EQUAL 1)
    set(xspe_pixels_interp ON)
endif()
if(XSPE_MACHINE_PIXELS AND XSPE_GPU_HAS_RASTER AND NOT xspe_pixels_interp)
    set(XSPE_PIXEL_FILES ${XSPE_CORE_GRVPIXEL} ${CMAKE_CURRENT_LIST_DIR}/pixelpicture.lisp
        ${CMAKE_CURRENT_LIST_DIR}/pixeldraws.lisp ${CMAKE_CURRENT_LIST_DIR}/pixelbatch.lisp)
    set(XSPE_PIXEL_RULES ${XSPE_MACHINE_PIXELS})
elseif(XSPE_MACHINE_PIXELS AND XSPE_GPU_HAS_PIXELS AND XSPE_MACHINE_PICTURES AND NOT xspe_pixels_interp)
    set(XSPE_PIXEL_FILES ${XSPE_CORE_GRVPIXEL} ${XSPE_PRESENT_RSX_PIXELS} ${CMAKE_CURRENT_LIST_DIR}/pixelpicture.lisp
        ${CMAKE_CURRENT_LIST_DIR}/nopixeldraws.lisp)
    set(XSPE_PIXEL_RULES ${XSPE_MACHINE_PIXELS})
elseif(XSPE_MACHINE_PIXELS)
    set(XSPE_PIXEL_FILES ${CMAKE_CURRENT_LIST_DIR}/nopixelpicture.lisp ${CMAKE_CURRENT_LIST_DIR}/nopixeldraws.lisp)
endif()
