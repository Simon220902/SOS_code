;; PC: after the join, l is overwritten under a Low pc, which clears the implicit flow.
;; run: --regs 1
;; expect: r2 High at the join (label 4), Low at exit
;; expect-pc-high: 1 2 3
;; expect-low: r0 r2
jeq r1, 0, +2           ; 0 -> 3
mov r2, 1               ; 1
ja +1                   ; 2 -> 4
mov r2, 2               ; 3
mov r2, 0               ; 4 join, pc Low
mov r0, r2
exit
