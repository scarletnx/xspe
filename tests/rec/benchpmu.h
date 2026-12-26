/* benchpmu.h - host nanosecond clock and user-space PMU counters for tests/rec/cpubench.lisp.
 * Force-included before resolute feature macros, so no system headers here.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef XSPE_REC_BENCHPMU_H
#define XSPE_REC_BENCHPMU_H
#ifndef __ASSEMBLER__

#define REC_BENCH_PASTE(p, n) p##_##n
#define REC_BENCH_N(p, n) REC_BENCH_PASTE(p, n)

#if defined(_MSC_VER)
#define REC_BENCH_U64 unsigned __int64
#else
#define REC_BENCH_U64 __UINT64_TYPE__
#endif

REC_BENCH_U64 REC_BENCH_N(CTIL_PREFIX, host_bench_ns)(void);
void REC_BENCH_N(CTIL_PREFIX, host_bench_pmu_begin)(void);
void REC_BENCH_N(CTIL_PREFIX, host_bench_pmu_end)(void);
REC_BENCH_U64 REC_BENCH_N(CTIL_PREFIX, host_bench_pmu_insns)(void);
REC_BENCH_U64 REC_BENCH_N(CTIL_PREFIX, host_bench_pmu_cycles)(void);

#endif
#endif
