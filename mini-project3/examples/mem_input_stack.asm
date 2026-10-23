;; Memory: secrets can also start out on the stack (--mem).
;; Here the 8 bytes at r10 - 8 are secret on entry.
;; run: --mem 504-511
;; expect (at exit): r2, r5 High; r3, r4 Low
;; expect-high: r2 r5
;; expect-low: r3 r4
ldxdw r2, [r10 + -8]    ; bytes 504..511 -> High
ldxdw r3, [r10 + -16]   ; bytes 496..503 -> Low
ldxw r4, [r10 + -12]    ; bytes 500..503 -> Low
ldxdw r5, [r10 + -12]   ; bytes 500..507, overlaps the secret -> High
exit
