/* Fixed RBP, caller-owned home area, two live roots. */
#ifdef DIRECT
#define OUTER_GC 48
#define OUTER_PTR 56
#else
#define OUTER_GC 32
#define OUTER_PTR 40
#endif
.text
.p2align 4
.globl sm_outer
sm_outer:
    pushq %rbp
    movq %rsp, %rbp
#ifdef DIRECT
    pushq %rbx
    subq $72, %rsp
    movq in_regs(%rip), %rbx
    movq $0, in_regs(%rip)
#else
    subq $48, %rsp
#endif
    movq in_outer(%rip), %rax
    movq %rax, OUTER_GC(%rsp)
    movq $0, in_outer(%rip)
    movq in_ptr(%rip), %rax
    movq %rax, OUTER_PTR(%rsp)
    movq $0, in_ptr(%rip)
    xorl %eax, %eax
#ifdef DIRECT
    /* Leave the original fifth argument in this frame. A conservative
     * scan across an MLF-to-MLF edge would pin it and fail the test. */
    movq in_inner(%rip), %rax
    movq %rax, 32(%rsp)
    movq $0, in_inner(%rip)
    xorl %eax, %eax
    xorl %ecx, %ecx
    xorl %edx, %edx
    xorl %r8d, %r8d
    xorl %r9d, %r9d
    callq sm_inner
#else
    callq sm_gap
#endif
.Lret:
    movq OUTER_GC(%rsp), %rax
    movq %rax, out_outer(%rip)
    movq OUTER_PTR(%rsp), %rax
    movq %rax, out_ptr(%rip)
#ifdef DIRECT
    movq %rbx, out_regs(%rip)
    addq $72, %rsp
    popq %rbx
#else
    addq $48, %rsp
#endif
    popq %rbp
    retq
.Lend:

.section .mlfsm$m,"dr"
.p2align 3
.Lu:
    .long 0x4d534d31
    .short 1, 2
    .long 1, 1, 20, .Lue-.Lu
    .quad 0
    .quad sm_outer
#ifdef DIRECT
    .long .Lend-sm_outer, 0x01000060
    .short 8, 1
#else
    .long .Lend-sm_outer, 0x01000040
    .short 0, 1
#endif
    .long 0
    .long (.Lret-sm_outer)+0x05000000, 0
#ifdef DIRECT
    .short 8, 0, 1, 1
#else
    .short 0, 0, 1, 1
#endif
    .long OUTER_GC / 8, 1, 2
    .p2align 3, 0
.Lue:
