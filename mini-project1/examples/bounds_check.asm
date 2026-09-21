    jsgt r2, 15, +10     ; r2 is an unknown input (Top)
    jslt r2, 0, +9
    mov r3, r2
    lsh r3, 2
    add r3, 4
    mov r4, r10
    sub r4, r3
    mov r5, 42
    stxb [r4+0], r5
    ldxb r0, [r4+0]
    ja +1
    mov r0, -1
    exit