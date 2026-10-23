;; Nested PC: while (h != 0) { for (j = 2; j != 0; j--) c++; h--; }
;; The inner loop has a constant bound but runs under the outer loop's High pc.
;; run: --regs 1
;; expect: pc High at 1..8, Low at 9..11; at exit r2, r3, r0 High; r4 Low
;; expect-pc-high: 1 2 3 4 5 6 7 8
;; expect-high: r0 r2 r3
;; expect-low: r4
mov r3, 0
jeq r1, 0, +7           ; 1 -> 9 outer test
mov r2, 2               ; 2
jeq r2, 0, +3           ; 3 -> 7 inner test
add r3, 1               ; 4
sub r2, 1               ; 5
ja -4                   ; 6 -> 3
sub r1, 1               ; 7
ja -8                   ; 8 -> 1
mov r4, 1               ; 9 after both loops
mov r0, r3
exit
