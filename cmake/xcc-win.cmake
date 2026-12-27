# SPDX-License-Identifier: GPL-3.0-or-later
# Import archives resolved by xcc in sdk/lib. Backend-specific additions stay with their targets.
set(xspe_win_tools kernel32 ucrt)
set(xspe_win_kit ws2_32 iphlpapi user32 gdi32 winmm advapi32 ${xspe_win_tools})
