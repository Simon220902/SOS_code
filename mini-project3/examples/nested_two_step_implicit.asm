;; Nested PC: l = 0; if (h) l = 1; if (l) m = 1;
;; The second test reads l, which looks public but is High after the first branch,
;; so the implicit flow continues into m.
;; run: --regs 1
;; expect: pc High at 3 and 5; at exit r2, r3 High
;; expect-pc-high: 3 5
;; expect-high: r2 r3
mov r2, 0
mov r3, 0
jeq r1, 0, +1           ; 2 -> 4
mov r2, 1               ; 3
jeq r2, 0, +1           ; 4 -> 6 test on a High register
mov r3, 1               ; 5
mov r0, r3              ; 6
exit
