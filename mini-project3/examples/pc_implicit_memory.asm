;; PC: implicit flows into memory. A constant stored under a High pc taints its slot.
;; run: --regs 1
;; expect (at exit): r0 High; r2 Low; stack[504..511] High
;; expect-pc-high: 2
;; expect-high: r0 m504-511
;; expect-low: r2
stdw [r10 + -8], 0
jeq r1, 0, +1           ; 1 -> 3
stdw [r10 + -8], 1      ; 2 pc High
ldxdw r0, [r10 + -8]    ; 3 join -> High
ldxdw r2, [r10 + -16]   ; untouched slot -> Low
exit
