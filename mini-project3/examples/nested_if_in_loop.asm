;; Nested PC: for (i = 4; i != 0; i--) { if (h) x = 1; }
;; The loop counter is updated after the inner join, so it stays Low.
;; run: --regs 1
;; expect: pc High only at 4; at exit r3, r0 High; r2 Low
;; expect-pc-high: 4
;; expect-high: r0 r3
;; expect-low: r2
mov r2, 4
mov r3, 0
jeq r2, 0, +4           ; 2 -> 7 loop test
jeq r1, 0, +1           ; 3 -> 5
mov r3, 1               ; 4
sub r2, 1               ; 5 inner join
ja -5                   ; 6 -> 2
mov r0, r3              ; 7
exit
