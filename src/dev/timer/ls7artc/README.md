<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/timer/ls7artc`: Loongson LS7A real-time clock

The calendar (TOY) and the 32768 Hz counter (RTC) with three alarms each, from the LS7A1000 manual ([LS7A1000] ch. 13) and
QEMU's `ls7a_rtc.c` ([QEMU]). The machine gives the time with `ls7artc-set-now` and asks `ls7artc-next` how far the next
alarm is. `dev-irq` bit 0 rises with an alarm and stays up until the reset, as in QEMU. The
tenths of a second read 0. The year is counted from 1900, as QEMU has it.
