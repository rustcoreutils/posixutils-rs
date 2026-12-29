score:
    .loc 1 4 1
    .cfi_startproc
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    subq $16, %rsp
.Lscore_0:
    movq %rdi, -8(%rbp)
    .loc 1 6 16
    cmpl $0, %esi
    setg %al
    movzbl %al, %eax
    leaq -8(%rbp), %rcx
    movl (%rcx), %ecx
    leaq -8(%rbp), %rdx
    movl 4(%rdx), %edx
    imull %esi, %edx
    movl %ecx, %esi
    addl %edx, %esi
    movl %ecx, %edx
    testl %eax, %eax
    movl %esi, %r10d
    cmovnel %r10d, %edx
    movl %edx, %eax
    .cfi_remember_state
    movq %rbp, %rsp
    popq %rbp
    .cfi_def_cfa %rsp, 8
    .cfi_restore %rbp
    ret
    .cfi_restore_state
    .cfi_endproc
.L.func_end.score:
.size score, .-score
