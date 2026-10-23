;; Nested PC: if (h) { if (l) x = 1; y = 2 } z = 3
;; The inner test is public, but everything inside the outer branch is control
;; dependent on h (transitively), so pc is High until the outer join.
;; run: --regs 1
;; expect: pc High at 1..3, Low at 4..5; at exit r3, r4 High; r5 Low
;; expect-pc-high: 1 2 3
;; expect-high: r3 r4
;; expect-low: r5
jeq r1, 0, +3           ; 0 -> 4 High test
jeq r2, 0, +1           ; 1 -> 3 Low test
mov r3, 1               ; 2
mov r4, 2               ; 3 inner join
mov r5, 3               ; 4 outer join
exit
