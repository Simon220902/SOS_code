;; r0: High, r1: Low
jeq r0, 0, +2
mov r1, 1
exit
;; l1:
mov r1, 2
exit
;; expect: r0: High, r1: High
;; run: --regs 0
;; expect-pc-high: 1 2 3 4
;; expect-high: r0 r1
