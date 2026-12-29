<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/misc/ged`: ACPI generic event device

The event selector and the sleep, status and reset registers of a hardware-reduced ACPI machine, from QEMU's
`generic_event_device.c` ([QEMU]). A machine maps the two windows to `ged-event-read` and `ged-register-write` and polls
`ged-take-action` for a power off or a restart. The hotplug windows are not described.
