;; run: --regs 1
    rsh r1, 1
    jgt r1, 0, +1
    mov r2, 0
    exit