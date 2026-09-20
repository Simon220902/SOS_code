; store 7 to a stack slot below the frame pointer, then load it back
mov r0, 7
stxdw [r10+-8], r0
mov r0, 0
ldxdw r0, [r10+-8]
exit
;; r0 == 7
