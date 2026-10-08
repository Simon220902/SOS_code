;; size_copy_loop: a loop over the region bounded by a copy of r2, after r2
;; has been overwritten.
;; Safe: the analysis tracks the copy (r7 = SIZE) and omits the check.
;; expected (value analysis): check omitted
    mov r7, r2          ; 0: save the size
    mov r2, 0           ; 1: r2 is reused
    mov r0, 0           ; 2
    mov r3, 0           ; 3: i = 0
    jge r3, r7, +6      ; 4: while i < size (to 11)
    mov r4, r1          ; 5
    add r4, r3          ; 6
    ldxw r5, [r4+0]     ; 7
    add r0, r5          ; 8
    add r3, 4           ; 9
    ja -7               ; 10: to 4
    exit                ; 11
