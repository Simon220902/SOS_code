;; Arithmetic: flow sensitivity. A register is only High until it is overwritten
;; by something Low (a flow-insensitive analysis would keep r2 High throughout).
;; run: --regs 1
;; expect (at exit): r2, r0 Low
;; expect-high: r1
;; expect-low: r0 r2
mov r2, r1      ; High
add r2, 1       ; still High
mov r2, 42      ; overwritten by a constant -> Low again
mov r0, r2
exit
