; classic signed/unsigned confusion: r1 looks negative to our signed interval tracking, so the
; UNSIGNED bounds check against it (jgt is unsigned, matching real hardware/the ISA) can't be
; narrowed at all -- jgt/jge/jlt/jle only narrow when both sides are already known non-negative.
; A real dynamic execution never reaches the "safe" load (a negative value reinterpreted
; unsigned is huge, so `r1 > 500` is always true and the branch is always taken), but our
; analysis can't prove that, so it explores the "safe" path as reachable too, with r1 completely
; unconstrained -- and the resulting address ends up unconstrained as well.
mov r1, 5
mov r2, 10
sub r1, r2
jgt r1, 500, +3
mov r3, r10
sub r3, r1
ldxb r0, [r3]
exit
