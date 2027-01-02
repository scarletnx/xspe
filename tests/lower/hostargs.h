/* hostargs.h - tests/lower/hostargs.lisp's host functions of 8 to 16 arguments, declared before the generated C
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef XSPE_TEST_HOSTARGS_H
#define XSPE_TEST_HOSTARGS_H
#include <stdint.h>
#include "ctilrt.h"

#define HA8 uint32_t a, uint64_t b, uint8_t c, int32_t d, uint32_t e, uint64_t f, uint8_t g, int32_t h
#define HA12 HA8, uint32_t i, uint64_t j, uint8_t k, int32_t l

uint64_t CTIL_N(host_ha8)(HA8);
uint64_t CTIL_N(host_ha9)(HA8, uint32_t i);
uint64_t CTIL_N(host_ha10)(HA8, uint32_t i, uint64_t j);
uint64_t CTIL_N(host_ha11)(HA8, uint32_t i, uint64_t j, uint8_t k);
uint64_t CTIL_N(host_ha12)(HA12);
uint64_t CTIL_N(host_ha13)(HA12, uint32_t m);
uint64_t CTIL_N(host_ha14)(HA12, uint32_t m, uint64_t n);
uint64_t CTIL_N(host_ha15)(HA12, uint32_t m, uint64_t n, uint8_t o);
uint64_t CTIL_N(host_ha16)(HA12, uint32_t m, uint64_t n, uint8_t o, int32_t p);

#endif
