;; Memory: the stack is tracked per byte, so loads of different sizes from
;; overlapping addresses get different levels.
;; run: --regs 1
;; expect (at exit): r2, r5 Low; r3, r4 High; stack[496..499, 505..511] High
stxdw [r10 + -8], r1    ; bytes 504..511 High
stb [r10 + -8], 0       ; byte 504 Low again
ldxb r2, [r10 + -8]     ; byte 504         -> Low
ldxh r3, [r10 + -8]     ; bytes 504..505   -> High
ldxw r4, [r10 + -4]     ; bytes 508..511   -> High
stxw [r10 + -16], r1    ; bytes 496..499 High
ldxb r5, [r10 + -12]    ; byte 500         -> Low
exit
