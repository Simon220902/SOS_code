;; Nested PC: if (l) { if (h) x = 1; y = 2 } z = 3
;; Only the inner then-branch runs under a High pc.
;; run: --regs 1
;; expect: pc High only at 2; at exit r3 High; r4, r5 Low
;; expect-pc-high: 2
;; expect-high: r3
;; expect-low: r4 r5
jeq r2, 0, +3           ; 0 -> 4 Low test
jeq r1, 0, +1           ; 1 -> 3 High test
mov r3, 1               ; 2
mov r4, 2               ; 3 inner join
mov r5, 3               ; 4 outer join
exit
