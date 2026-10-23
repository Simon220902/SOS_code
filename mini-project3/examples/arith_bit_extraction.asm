;; Arithmetic: leaking a single bit is still a leak.
;; r2 holds the sign bit of h, r3 its parity.
;; run: --regs 1
;; expect (at exit): r2, r3, r0 High
;; expect-high: r0 r1 r2 r3
mov r2, r1
rsh r2, 63      ; sign bit of h
mov r3, r1
and r3, 1       ; lowest bit of h
mov r0, r2
or r0, r3
exit
