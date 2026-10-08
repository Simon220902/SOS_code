;; signed_bound: r3 is arbitrary; the signed test r3 < 64 also holds for
;; every negative r3, so r1 + r3 can lie anywhere.
;; Unsafe: the check must be kept.
;; expected (value analysis): check kept
    jsge r3, 64, +3     ; 0: to 4
    mov r4, r1          ; 1
    add r4, r3          ; 2
    ldxw r0, [r4+0]     ; 3
    exit                ; 4
