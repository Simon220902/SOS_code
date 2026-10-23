;; PC: while (h != 0) { l++; h--; }
;; l ends up equal to h, purely through control flow.
;; Code after the loop runs under a Low pc again (the analysis is termination-insensitive).
;; run: --regs 1
;; expect: pc High at 1..4; at exit r2, r0 High; r3 Low
;; expect-pc-high: 1 2 3 4
;; expect-high: r0 r2
;; expect-low: r3
mov r2, 0
jeq r1, 0, +3           ; 1 -> 5 loop test
add r2, 1               ; 2
sub r1, 1               ; 3
ja -4                   ; 4 -> 1
mov r3, 7               ; 5 after the loop
mov r0, r2
exit
