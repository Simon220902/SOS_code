;; Memory: the stored value is a constant, but the address depends on h, so
;; which byte got overwritten reveals h. The whole stack becomes High.
;; run: --regs 1
;; expect (at exit): r2, r3 High; whole stack High
;; expect-high: r2 r3 m0-511
and r1, 7
mov r2, r10
sub r2, 8
add r2, r1              ; secret-dependent address -> r2 High
stb [r2 + 0], 1
ldxb r3, [r10 + -16]    ; never written, but High now
exit
