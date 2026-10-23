;; Memory: a Low store through an unknown pointer changes nothing (sound: it can't
;; make anything more secret), but a load through one reads the join of the whole stack.
;; run: --regs 1
;; expect (at exit): r3 High; r4 Low
;; expect-high: r3
;; expect-low: r4
stxdw [r10 + -8], r1    ; one secret slot
mov r2, r10
add r2, -16
stdw [r2 + 0], 0        ; Low store through an unknown pointer: no change
ldxdw r3, [r2 + 0]      ; could read the secret slot -> High
ldxdw r4, [r10 + -16]   ; precise address -> Low
exit
