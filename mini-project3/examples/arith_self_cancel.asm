;; Arithmetic: imprecision. Every register below always ends up 0, so nothing
;; about h actually leaks, but the analysis only looks at levels, not values.
;; run: --regs 1
;; expect (at exit): r2, r3, r4, r5 High (false positives)
;; expect-high: r2 r3 r4 r5
mov r2, r1
xor r2, r1      ; h ^ h = 0
mov r3, r1
sub r3, r3      ; h - h = 0
mov r4, r1
mul r4, 0       ; h * 0 = 0
mov r5, r1
and r5, 0       ; h & 0 = 0
exit
