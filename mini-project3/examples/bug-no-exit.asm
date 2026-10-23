    mov r2, 0
    jeq r1, 0, +1
    mov r2, 1
    stxdw [r10+-8], r2
    ja -5
