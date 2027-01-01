/* nocodelv2.c - the recompiler's code cache in a program that writes code for others and runs none of it: cbcaot, whose
 * code goes into an object. Its Lisp is the recompiler's (src/rec), which names these; who calls one all the same is
 * stopped with its name, as there is no memory that could take the code (codelv2.c has a kit's).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "ctilrt.h"
#include "lv2.h"
#include "lv2core.h"

#define NO_CODE(type, name, ...) \
	type CTIL_N(name)(__VA_ARGS__) \
	{ \
		lv2_fatal("this program runs no code that it makes", #name); \
	}

NO_CODE(uint64_t, host_code_base, void)
NO_CODE(uint32_t, host_code_used, void)
NO_CODE(uint32_t, host_code_commit, const uint8_t *buf, uint32_t len)
NO_CODE(uint64_t, host_code_stub, const uint8_t *buf, uint32_t len)
NO_CODE(uint64_t, host_code_link_at, uint32_t cell)
NO_CODE(void, host_code_link, uint32_t cell, uint32_t entry, uint64_t pc, uint32_t len)
NO_CODE(void, host_code_link_jmp, uint32_t cell, uint32_t jmp_off, uint32_t miss_off, uint32_t cmp_off, uint32_t chain_off,
	uint32_t max_need)
NO_CODE(void, host_code_link_probe_set, uint32_t cell, uint8_t v)

/* the bitcode's own calls of its host: only its interpreter makes them (src/isa/cbc) */
NO_CODE(int64_t, host_cbc_sys, uint32_t k, uint64_t a0, uint64_t a1, uint64_t a2, uint64_t a3, uint64_t a4, uint64_t a5)
NO_CODE(int64_t, host_cbc_hcall, uint32_t k)
