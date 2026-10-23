;; Unstructured: like unstructured_break, but breaking leaves the whole program.
;; Now there is no common join after the loop, so the code after it is High:
;; reaching it reveals that h never matched.
;; run: --regs 1
;; expect: pc High at 2..9; at exit r2, r4 High
;; expect-pc-high: 2 3 4 5 6 7 8 9
;; expect-high: r2 r4
mov r2, 8
mov r3, 0
jeq r2, 0, +5           ; 2 -> 8 loop test
jne r1, r2, +2          ; 3 -> 6
mov r0, 1               ; 4
exit                    ; 5 break out of the program
sub r2, 1               ; 6
ja -6                   ; 7 -> 2
mov r4, 1               ; 8 after the loop
exit
