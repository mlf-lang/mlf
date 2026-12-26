/* Model the Win64 NCG push order. Preserve each nonvolatile GP. */
.text
.p2align 4
.globl sm_inner
sm_inner:
    pushq %rbp
    movq %rsp, %rbp
    pushq %rbx
    pushq %rsi
    pushq %rdi
    pushq %r12
    pushq %r13
    pushq %r14
    pushq %r15
    subq $56, %rsp
    xorl %ebx, %ebx
    xorl %esi, %esi
    xorl %edi, %edi
    xorl %r12d, %r12d
    xorl %r13d, %r13d
    xorl %r14d, %r14d
    xorl %r15d, %r15d
#ifdef DIRECT
    /* Receive the fifth argument from caller SP+32. Only the new home
     * at our SP+48 is live when the collector runs. */
    movq 48(%rbp), %rax
#else
    movq in_inner(%rip), %rax
    movq $0, in_inner(%rip)
#endif
    movq %rax, 48(%rsp)

    /* C varargs: RDX is homed by the callee. Arguments five and six
     * occupy the caller's outgoing area immediately below our LGc. */
    movl $5, %ecx
    movq in_args(%rip), %rdx
    movq $0, in_args(%rip)
    xorl %r8d, %r8d
    xorl %r9d, %r9d
    movq in_args+8(%rip), %rax
    movq %rax, 32(%rsp)
    movq $0, in_args+8(%rip)
    movq in_args+16(%rip), %rax
    movq %rax, 40(%rsp)
    movq $0, in_args+16(%rip)
    xorl %eax, %eax
    callq sm_collect
.Lret:
    movq 48(%rsp), %rax
    movq %rax, out_inner(%rip)
    addq $56, %rsp
    popq %r15
    popq %r14
    popq %r13
    popq %r12
    popq %rdi
    popq %rsi
    popq %rbx
    popq %rbp
    retq
.Lend:

.section .mlfsm$m,"dr"
.p2align 3
.Lu:
    .long 0x4d534d31
    .short 1, 2
#ifdef TRANSIENT
    .long 1, 1, 24, .Lue-.Lu
    .quad 0
    .quad sm_inner
    .long .Lend-sm_inner, 0
    .short 0, 1
    .long 0
    /* Overflow and transient override. Bitmap bit 6 at base zero. */
    .long (.Lret-sm_inner)+0x03000000, 0
    .short 0, 0, 1, 0
    .long 0, 128
    .short 0xf0c8, 1
    .long 0x40
#else
    .long 1, 1, 0, .Lue-.Lu
    .quad 0
    .quad sm_inner
    /* 56 local + 56 saved GP + 16 FP/PC. Inline LGc at word 6. */
    .long .Lend-sm_inner, 0x01000080
    .short 0xf0c8, 1
    .long 0
    .long .Lret-sm_inner, 0x00060001
#endif
.Lue:
