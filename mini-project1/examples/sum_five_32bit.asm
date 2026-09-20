; same loop as sum_five.asm, but using 32-bit arithmetic throughout
mov32 r0, 0
mov32 r1, 5
ja +2
add32 r0, r1
sub32 r1, 1
jgt r1, 0, +-3
exit
