# SPDX-License-Identifier: GPL-3.0-or-later
# Plain target_link_libraries names must reach xcc as -lname, not name.lib.
set(CMAKE_LINK_LIBRARY_FLAG "-l")
set(CMAKE_LINK_LIBRARY_SUFFIX "")
