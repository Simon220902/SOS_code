    mov r0, 7
    jeq r2, 0, +1
    mov r0, 8
    stxdw [r10+-8], r0
    ldxdw r1, [r10+-8]
    exit