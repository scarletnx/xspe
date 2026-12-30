# SPDX-License-Identifier: GPL-3.0-or-later
# The Java Virtual Machine as a machine (src/sys/jvm/README.md): its guest
# is the bytecode of src/isa/jvm, of the edition XSPE_JVM_MODELS names
# first (se21 by default); the kit runs the static main of one class file.
# No GPU and no display. The class library is HLE (hle/, an HLE area): in
# lle the class loads and runs, and its first reference to the library
# stops the run with the class's name.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Java")
set(XSPE_MACHINE_KIND program)
set(XSPE_GUESTS jvm)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_AREAS sys/jvm/hle)
set(XSPE_MACHINE_HLE_AREAS sys/jvm/hle)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
