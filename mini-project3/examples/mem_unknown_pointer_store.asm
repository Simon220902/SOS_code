;; Memory: the analysis only knows where r10 points. A High value stored through
;; any other register could land anywhere, so the whole stack becomes High,
;; even though r2 really is r10 - 8 here.
;; run: --regs 1
;; expect (at exit): r3 High (false positive); whole stack High
;; expect-high: r3 m0-511
stdw [r10 + -16], 7     ; public slot
mov r2, r10
add r2, -8              ; r2 = r10 - 8, but that isn't tracked
stxdw [r2 + 0], r1      ; High store through an unknown pointer
ldxdw r3, [r10 + -16]   ; was public, now High
exit
