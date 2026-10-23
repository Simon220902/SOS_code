;; PC: imprecision. Both branches assign the same constant, so l reveals nothing,
;; but every write under a High pc is High.
;; run: --regs 1
;; expect (at exit): r2 High (false positive)
;; expect-pc-high: 1 2 3
;; expect-high: r2
jeq r1, 0, +2           ; 0 -> 3
mov r2, 1               ; 1
ja +1                   ; 2 -> 4
mov r2, 1               ; 3
mov r0, r2              ; 4 join
exit
