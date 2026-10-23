;; Misc: l = 0; while (l != h) l++;
;; Copies h into l without ever assigning from h. The analysis catches it because
;; the increment runs under the loop's High pc.
;; run: --regs 1
;; expect: at exit r2, r0 High
;; expect-pc-high: 1 2 3
;; expect-high: r0 r2
mov r2, 0
jeq r2, r1, +2          ; 1 -> 4
add r2, 1               ; 2
ja -3                   ; 3 -> 1
mov r0, r2              ; 4
exit
