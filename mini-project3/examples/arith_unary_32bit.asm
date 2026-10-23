;; Arithmetic: unary operations and 32-bit ALU ops propagate levels like the 64-bit ones.
;; run: --regs 1
;; expect (at exit): r2 High; r3 Low
;; expect-high: r2
;; expect-low: r3
mov32 r2, r1    ; lower half of h -> High
neg32 r2        ; still High
mov r3, 5
neg r3          ; -5 -> Low
exit
