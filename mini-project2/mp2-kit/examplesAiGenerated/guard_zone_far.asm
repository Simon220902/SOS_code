;; guard_zone_far: reads DB + 40000, which lies beyond the guard zone for
;; small regions. The check must be kept in every configuration.
;; expected (value analysis): check kept
    mov r3, r1          ; 0
    add r3, 40000       ; 1
    ldxw r0, [r3+0]     ; 2
    exit                ; 3
