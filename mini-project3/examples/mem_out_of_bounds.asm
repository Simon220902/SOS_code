;; Memory: an access that doesn't fit inside the 512-byte frame (here an 8-byte
;; store at r10 - 4) is treated like a store through an unknown pointer.
;; run: --regs 1
;; expect (at exit): r2 High; whole stack High
;; expect-high: r2 m0-511
stdw [r10 + -16], 0
stxdw [r10 + -4], r1    ; runs past the top of the frame
ldxdw r2, [r10 + -16]   ; High
exit
