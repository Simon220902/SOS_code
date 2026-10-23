;; Unstructured: if (h) return 0; l = 1; return l
;; The branch has no join: one side exits on its own. Nothing post-dominates the
;; branch, so everything after it is control dependent on h. Reaching label 4 at
;; all reveals h == 0.
;; run: --regs 1
;; expect: pc High at 2..6; at exit r2, r0 High
;; expect-pc-high: 2 3 4 5 6
;; expect-high: r0 r2
mov r2, 0
jeq r1, 0, +2           ; 1 -> 4
mov r0, 0               ; 2
exit                    ; 3 early exit
mov r2, 1               ; 4
mov r0, r2
exit
