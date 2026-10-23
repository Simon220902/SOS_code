;; Arithmetic: explicit flows through moves and ALU operations.
;; r2 copies h, r3 is computed from h, r4 only ever sees constants.
;; run: --regs 1
;; expect (at exit): r1, r2, r3, r0 High; r4 Low
;; expect-high: r0 r1 r2 r3
;; expect-low: r4
mov r2, r1      ; r2 := h          -> High
mov r3, 10
add r3, r2      ; r3 := 10 + h     -> High
mov r4, 3
mul r4, 7       ; constants only   -> Low
mov r0, r3
exit
