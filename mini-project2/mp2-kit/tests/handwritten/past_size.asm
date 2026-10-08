;; past_size: an index below the size, but the access adds 4, so it can
;; read the word at DL (DB + [0, SIZE-1] + 4).
;; Unsafe: the check must be kept.
;; expected (value analysis): check kept
    jge r3, r2, +4      ; 0: to 5
    mov r4, r1          ; 1
    add r4, r3          ; 2
    ldxw r0, [r4+4]     ; 3
    exit                ; 4
    exit                ; 5
