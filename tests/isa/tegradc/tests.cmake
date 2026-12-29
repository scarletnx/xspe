# SPDX-License-Identifier: GPL-3.0-or-later
# The Tegra display controller's windows as instructions (src/isa/tegradc/pixel.lisp, src/dev/soc/tegra/dcrows.lisp) against TDC-PIXEL, in a
# build with Tegra's blocks (the nx machine's lle mode): some lines of 6 random panels evaluated, 400 whole ones lowered. The graph's
# function is made here, with the search.
if(XSPE_TEGRA)
    set(tegradc_t ${CMAKE_CURRENT_LIST_DIR})
    set(tegradc_judge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK}
        ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${XSPE_TEGRADC} ${PROJECT_SOURCE_DIR}/src/dev/soc/tegra/dcrows.lisp
        ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH})
    xspe_eval_test(tegradc_pixel ${tegradc_judge} ${tegradc_t}/few.lisp ${tegradc_t}/pixel.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
    xspe_lower_test(tegradc_pixel ${tegradc_judge} ${tegradc_t}/all.lisp ${tegradc_t}/pixel.lisp)
endif()
