/* multislot_stub.h - host_vkp_slot_* prototypes for lower_multislot (tests/lower/multislot.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef XSPE_TEST_MULTISLOT_STUB_H
#define XSPE_TEST_MULTISLOT_STUB_H
#include <stdint.h>
#include "ctilrt.h"

int32_t CTIL_N(host_vkp_slot_open)(uint32_t slot, uint32_t has_bdf,
	uint32_t pci_domain, uint32_t pci_bus, uint32_t pci_dev, uint32_t pci_fn);
uint64_t CTIL_N(host_vkp_slot_device)(uint32_t slot);
int32_t CTIL_N(host_vkp_slot_dispatch)(uint32_t slot, const uint32_t *spv, uint32_t spv_n,
	const uint32_t *params, uint32_t params_n, uint32_t *data, uint32_t data_off, uint32_t data_n,
	uint32_t gx, uint32_t gy, uint32_t gz);
int32_t CTIL_N(host_vkp_slot_wait)(uint32_t slot);
uint64_t CTIL_N(host_vkp_slot_probe_ns)(uint32_t slot);
uint64_t CTIL_N(host_vkp_slot_last_ns)(uint32_t slot);
void CTIL_N(host_vkp_slot_close)(uint32_t slot);

#endif
