;; r0: High, r1: Low
jeq r0, 0, +2
mov r1, 1
exit
;; l1:
mov r1, 2
exit
;; expect: r0: High, r1: High
;; run: --regs 0
