;; Unstructured: for (i = 8; i != 0; i--) { if (h == i) break; n++ }  done = 1
;; The High break makes whether the loop keeps going depend on h, so the counter
;; and the loop test are High too. Both ways out of the loop meet at label 7,
;; which post-dominates everything, so done is Low.
;; run: --regs 1
;; expect: pc High at 2..6, Low at 7..8; at exit r2, r3 High; r4 Low
;; expect-pc-high: 2 3 4 5 6
;; expect-high: r2 r3
;; expect-low: r4
mov r2, 8
mov r3, 0
jeq r2, 0, +4           ; 2 -> 7 loop test
jeq r1, r2, +3          ; 3 -> 7 break
add r3, 1               ; 4
sub r2, 1               ; 5
ja -5                   ; 6 -> 2
mov r4, 1               ; 7 after the loop
exit
