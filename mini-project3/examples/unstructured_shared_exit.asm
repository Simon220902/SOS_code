;; Unstructured: the same program as unstructured_early_exit, except the early
;; return jumps to a shared tail instead of exiting on its own.
;; The tail post-dominates the branch, so pc is Low again there.
;; run: --regs 1
;; expect: pc High at 2..5, Low at 6..7; at exit r0, r2 High; r3 Low
;; expect-pc-high: 2 3 4 5
;; expect-high: r0 r2
;; expect-low: r3
mov r2, 0
jeq r1, 0, +2           ; 1 -> 4
mov r0, 0               ; 2
ja +2                   ; 3 -> 6
mov r2, 1               ; 4
mov r0, r2              ; 5
mov r3, 9               ; 6 shared tail
exit
