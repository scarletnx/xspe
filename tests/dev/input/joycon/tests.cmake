# SPDX-License-Identifier: GPL-3.0-or-later
# A Joy-Con on the console's rail (src/dev/input/joycon) behind Tegra's UART
# (src/dev/soc/tegra/uart.lisp) on a serial line (src/dev/io/serial), in a
# build with them (the nx machine's lle mode): the captured handshake, the
# device commands, the HID commands, the flash, the input report with buttons
# pressed, the silence and the detach.
if(XSPE_TEGRA AND XSPE_JOYCON)
    xspe_eval_test(dev_joycon ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_JOYCON}
        ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/joycon.lisp)
    # the same code lowered to C and run, as the kit has it: the handshake and a report
    xspe_lower_run(lower_dev_joycon dev_joycon ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL}
        ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${CMAKE_CURRENT_LIST_DIR}/lower.lisp NO_ECL)
endif()
