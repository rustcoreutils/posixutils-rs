score:
    .loc 1 4 1
    .cfi_startproc
    stp x29, x30, [sp, #-32]!
    .cfi_def_cfa_offset 32
    .cfi_offset x29, -32
    .cfi_offset x30, -24
    mov x29, sp
    .cfi_def_cfa_register x29
.Lscore_0:
    str x0, [x29, #24]
    str w1, [x29, #16]
    .loc 1 6 12
    ldr w0, [x29, #16]
    cmp w0, #0
    cset x1, gt
    cmp w1, #0
    cset x0, ne
    add x1, x29, #24
    ldr w1, [x1]
    add x2, x29, #24
    ldr w2, [x2, #4]
    ldr w3, [x29, #16]
    mul w2, w2, w3
    add w1, w1, w2
    add x2, x29, #24
    ldr w2, [x2]
    cmp w0, #0
    mov w10, w1
    mov w11, w2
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
.L.func_end.score:
.size score, .-score
