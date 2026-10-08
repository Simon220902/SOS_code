;; eq_bound: a loop that stops when i == 64, but i starts at an arbitrary
;; value, so the loop can run past the region (and for a long time).
;; Unsafe: the check must be kept; the narrowing of jeq/jne must not
;; assume i <= 64.
;; expected (value analysis): check kept
    jeq r3, 64, +5      ; 0: to 6
    mov r4, r1          ; 1
    add r4, r3          ; 2
    ldxw r5, [r4+0]     ; 3
    add r3, 4           ; 4
    ja -6               ; 5: to 0
    exit                ; 6
