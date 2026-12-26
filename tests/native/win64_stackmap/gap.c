/* Compile just this non-leaf without unwind tables for the fallback case.
 * Keep a return PC in this function after the call. */
extern void sm_mid(void);
__attribute__((noinline)) void sm_gap(void) {
    sm_mid();
    __asm__ volatile("" ::: "memory");
}
