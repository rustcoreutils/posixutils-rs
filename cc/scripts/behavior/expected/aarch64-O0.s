score:
    .cfi_startproc
    stp x29, x30, [sp, #-32]!
    .cfi_def_cfa_offset 32
    .cfi_offset x29, -32
    .cfi_offset x30, -24
    mov x29, sp
    .cfi_def_cfa_register x29
.Lscore_0:
    str x0, [x29, #24]
    mov w0, w1
    cmp w0, #0
    cset x2, gt
    cmp w2, #0
    cset x0, ne
    add x2, x29, #24
    ldr w2, [x2]
    add x3, x29, #24
    ldr w3, [x3, #4]
    mul w3, w3, w1
    add w2, w2, w3
    add x1, x29, #24
    ldr w1, [x1]
    cmp w0, #0
    mov w10, w2
    mov w11, w1
    csel w3, w10, w11, ne
    mov w0, w3
    .cfi_remember_state
    mov sp, x29
    .cfi_def_cfa sp, 32
    ldp x29, x30, [sp], #32
    .cfi_restore x30
    .cfi_restore x29
    .cfi_def_cfa_offset 0
    ret
    .cfi_restore_state
    .cfi_endproc
.size score, .-score
