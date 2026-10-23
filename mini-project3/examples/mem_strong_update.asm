;; Memory: storing through r10 with a constant offset is a strong update,
;; so overwriting a secret slot with a constant makes it Low again.
;; run: --regs 1
;; expect (at exit): r2 Low; stack all Low
;; expect-low: r2 m0-511
stxdw [r10 + -8], r1    ; slot High
stdw [r10 + -8], 0      ; overwritten by a constant -> Low
ldxdw r2, [r10 + -8]    ; Low
exit
