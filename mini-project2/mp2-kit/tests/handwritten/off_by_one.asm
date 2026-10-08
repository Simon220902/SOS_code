;; off_by_one: sums the words of the data region, but the loop runs while
;; i <= size instead of i < size, so the last iteration reads the word at DL.
;; Unsafe: the analysis must keep the check (it infers DB + [0, SIZE]).
;; expected (value analysis): check kept
    mov r0, 0           ; 0
    mov r3, 0           ; 1: i = 0
    jgt r3, r2, +6      ; 2: while i <= size (to 9)
    mov r4, r1          ; 3
    add r4, r3          ; 4
    ldxw r5, [r4+0]     ; 5
    add r0, r5          ; 6
    add r3, 4           ; 7
    ja -7               ; 8: to 2
    exit                ; 9
