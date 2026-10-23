;; Memory: a secret spilled to the stack and reloaded is still a secret,
;; even after the register it came from has been cleared.
;; run: --regs 1
;; expect (at exit): r1 Low; r2 High; stack[504..511] High
;; expect-high: r2 m504-511
;; expect-low: r1
stxdw [r10 + -8], r1    ; spill h to bytes 504..511
mov r1, 0               ; r1 is Low now
ldxdw r2, [r10 + -8]    ; reload -> High
exit
