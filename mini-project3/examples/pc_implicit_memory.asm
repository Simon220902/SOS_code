;; PC: implicit flows into memory. A constant stored under a High pc taints its slot.
;; run: --regs 1
;; expect (at exit): r0 High; r2 Low; stack[504..511] High
stdw [r10 + -8], 0
jeq r1, 0, +1           ; 1 -> 3
stdw [r10 + -8], 1      ; 2 pc High
ldxdw r0, [r10 + -8]    ; 3 join -> High
ldxdw r2, [r10 + -16]   ; untouched slot -> Low
exit
