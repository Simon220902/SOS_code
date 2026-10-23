;; PC: if (h == 0) l = 1 else l = 2
;; Neither branch copies h, but the final value of l reveals it (implicit flow).
;; The join point post-dominates the branch, so pc is Low again from label 5.
;; run: --regs 1
;; expect: pc High at 2..4, Low at 5..7; at exit r2, r0 High; r3 Low
;; expect-pc-high: 2 3 4
;; expect-high: r0 r2
;; expect-low: r3
mov r2, 0
jeq r1, 0, +2           ; 1 -> 4
mov r2, 2               ; 2 else
ja +1                   ; 3 -> 5
mov r2, 1               ; 4 then
mov r3, 5               ; 5 join
mov r0, r2
exit
