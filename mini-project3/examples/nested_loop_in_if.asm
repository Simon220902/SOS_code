;; Nested PC: if (h) { for (i = 3; i != 0; i--) n++ }
;; The loop's own test only reads public data, but the loop sits inside a High branch,
;; so its counter and body run under a High pc.
;; run: --regs 1
;; expect: pc High at 2..6, Low at 7..8; at exit r2, r3, r0 High
;; expect-pc-high: 2 3 4 5 6
;; expect-high: r0 r2 r3
mov r3, 0
jeq r1, 0, +5           ; 1 -> 7
mov r2, 3               ; 2
jeq r2, 0, +3           ; 3 -> 7 loop test
add r3, 1               ; 4
sub r2, 1               ; 5
ja -4                   ; 6 -> 3
mov r0, r3              ; 7
exit
