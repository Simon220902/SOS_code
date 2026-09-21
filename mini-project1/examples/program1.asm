    mov r0, 0
    add r0, 3
    jslt r0, 10, +-2
    stxdw [r10+-8], r0
    ldxdw r0, [r10+-8]
    exit