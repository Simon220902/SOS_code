;; Unstructured: the two arms of a High branch merge in the middle (label 2)
;; instead of at the end. Label 2 post-dominates the branch, so the later test
;; on the public r3 only depends on r3, and pc is Low from 2 onwards.
;; run: --regs 1
;; expect: pc High at 1, 4, 5; Low at 2, 3, 6..8; at exit r2 High; r4, r5 Low
;; expect-pc-high: 1 4 5
;; expect-high: r2
;; expect-low: r4 r5
jeq r1, 0, +3           ; 0 -> 4 High test
mov r2, 1               ; 1
jeq r3, 0, +3           ; 2 -> 6 merge point, Low test
ja +3                   ; 3 -> 7
mov r2, 2               ; 4
ja -4                   ; 5 -> 2 jump back into the other arm
mov r4, 1               ; 6
mov r5, 1               ; 7
exit
