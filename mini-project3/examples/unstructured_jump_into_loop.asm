;; Unstructured: an irreducible loop with two entries. Depending on h we either
;; enter at the loop test or jump straight into the middle of the body.
;; The loop exit still post-dominates everything, so pc is Low there.
;; run: --regs 1
;; expect: pc High at 3..6, Low at 7..8; at exit r2, r3 High; r4 Low
;; expect-pc-high: 3 4 5 6
;; expect-high: r2 r3
;; expect-low: r4
mov r2, 3
mov r3, 0
jne r1, 0, +2           ; 2 -> 5 jump into the middle of the loop
jeq r2, 0, +3           ; 3 -> 7 loop test
add r3, 1               ; 4
sub r2, 1               ; 5 second entry
ja -4                   ; 6 -> 3
mov r4, 1               ; 7 loop exit
exit
