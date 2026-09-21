    mov r0, 0
    mov r1, 8
    mul r0, 31
    xor r0, r1
    sub r1, 1
    jsgt r1, 0, +-4
    exit