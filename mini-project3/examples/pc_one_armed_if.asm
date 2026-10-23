;; PC: if (h != 0) l = 1
;; The path that skips the assignment never writes l, but l is High afterwards anyway:
;; l == 0 tells you h == 0.
;; run: --regs 1
;; expect (at exit): r2, r0 High
;; expect-pc-high: 2
;; expect-high: r0 r2
mov r2, 0
jeq r1, 0, +1           ; 1 -> 3
mov r2, 1               ; 2
mov r0, r2              ; 3 join
exit
