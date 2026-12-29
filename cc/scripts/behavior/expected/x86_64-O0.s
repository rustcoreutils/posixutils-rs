score:
    .cfi_startproc
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    subq $16, %rsp
.Lscore_0:
    movq %rdi, -8(%rbp)
    movl %esi, %eax
    cmpl $0, %eax
    setg %cl
    movzbl %cl, %ecx
    cmpl $0, %ecx
    setne %al
    movzbl %al, %eax
    leaq -8(%rbp), %rcx
    movl (%rcx), %ecx
    leaq -8(%rbp), %rdx
    movl 4(%rdx), %edx
    imull %esi, %edx
    addl %edx, %ecx
    leaq -8(%rbp), %rdx
    movl (%rdx), %edx
    movl %edx, %esi
    testl %eax, %eax
    movl %ecx, %r10d
    cmovnel %r10d, %esi
    movl %esi, %eax
    .cfi_remember_state
    movq %rbp, %rsp
    popq %rbp
    .cfi_def_cfa %rsp, 8
    .cfi_restore %rbp
    ret
    .cfi_restore_state
    .cfi_endproc
.size score, .-score
