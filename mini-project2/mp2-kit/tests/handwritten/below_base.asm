;; below_base: an index below 64 subtracted from r1 lies below DB
;; (DB + [-63, 0]).
;; Unsafe: the check must be kept.
;; expected (value analysis): check kept
    jge r3, 64, +4      ; 0: to 5
    mov r4, r1          ; 1
    sub r4, r3          ; 2
    ldxw r0, [r4+0]     ; 3
    exit                ; 4
    exit                ; 5
