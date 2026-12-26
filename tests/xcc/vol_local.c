/* SPDX-License-Identifier: GPL-3.0-or-later
 * Regression test: volatile local variables and volatile local pointers to stack
 * slots must never be eliminated by Pass A, promoted by Pass B, store-forwarded
 * by aot-opt-all, or folded to addi by aot-fold-sp-addr in cbcaot.
 */
#include <stdio.h>

int vol_local_rw(int x) {
    volatile int v = x;
    int a = v;
    int b = v;
    v = a + 1;
    return a + b;
}

int vol_local_dead_store(int x) {
    volatile int v = x;
    v = x + 1;
    return x;
}

int vol_sp_ptr(int x) {
    int local = x;
    int *volatile vp = &local;
    return *vp;
}

int main(void) {
    if (vol_local_rw(20) != 40) return 1;
    if (vol_local_dead_store(7) != 7) return 2;
    if (vol_sp_ptr(42) != 42) return 3;
    printf("vol_local ok\n");
    return 0;
}
