;; PC: the same if-then-else as pc_if_then_else, but testing the public r2.
;; pc stays Low everywhere.
;; run: --regs 1
;; expect: pc Low everywhere; at exit r3 Low
;; expect-pc-high:
;; expect-low: r0 r3
jeq r2, 0, +2           ; 0 -> 3
mov r3, 1               ; 1
ja +1                   ; 2 -> 4
mov r3, 2               ; 3
mov r0, r3              ; 4 join
exit
