; r1 is high, r0 is low
    add r0, 1 ; pc = high
    sub r1, 1 ; pc = high 
    jne r1, 0, +-3 ; pc = high
    exit ; pc = low

    ; {0, 1, 2, 3}
    ; r1 is high, r0 is low
    ; | 0: add r0, 1 ; pc = high
    ; v
    ; r1 is high, r0 is high
    ; | sub r1, 1 ; pc = high
    ; v
