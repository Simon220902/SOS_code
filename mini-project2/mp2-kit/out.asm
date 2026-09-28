mov r11, r1
mov r12, r5
add r12, 0
jlt r12, r11, +3
jge r12, r10, +2
ldxw r0, [r5]
exit
error
