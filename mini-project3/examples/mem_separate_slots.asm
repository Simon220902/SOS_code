;; Memory: a secret and a public stack slot side by side don't contaminate each other.
;; run: --regs 1
;; expect (at exit): r3 Low; r4 High
;; expect-high: r4 m504-511
;; expect-low: r3 m496-503
stxdw [r10 + -8], r1    ; secret slot (bytes 504..511)
mov r2, 7
stxdw [r10 + -16], r2   ; public slot (bytes 496..503)
ldxdw r3, [r10 + -16]   ; Low
ldxdw r4, [r10 + -8]    ; High
exit
