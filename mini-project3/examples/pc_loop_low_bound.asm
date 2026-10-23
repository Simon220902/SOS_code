;; PC: for (i = 10; i != 0; i--) acc += h;
;; The loop test is public, so pc stays Low; acc is High through an explicit flow only.
;; run: --regs 1
;; expect: pc Low everywhere; at exit r3 High; r2, r0 Low
;; expect-pc-high:
;; expect-high: r3
;; expect-low: r0 r2
mov r2, 10              ; i
mov r3, 0               ; acc
jeq r2, 0, +3           ; 2 -> 6
add r3, r1              ; 3
sub r2, 1               ; 4
ja -4                   ; 5 -> 2
mov r0, r2              ; 6
exit
