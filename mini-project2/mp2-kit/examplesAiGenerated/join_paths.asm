;; join_paths: two branches set r4 to DB + 8 and to DL - 16; after the join
;; r4 = DB + [8, SIZE-16].
;; Safe: the analysis can omit the check (join of two pointers).
;; expected (value analysis): check omitted
    jeq r3, 0, +3       ; 0: to 4
    mov r4, r1          ; 1
    add r4, 8           ; 2
    ja +2               ; 3: to 6
    mov r4, r10         ; 4
    add r4, -16         ; 5
    ldxw r0, [r4+0]     ; 6
    exit                ; 7
