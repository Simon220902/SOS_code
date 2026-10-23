;; Misc: spins forever if h != 0, so getting to label 1 at all reveals h == 0.
;; The self loop doesn't stop label 1 from post-dominating the branch, so the
;; analysis (being termination-insensitive) reports r2 as Low.
;; run: --regs 1
;; expect: pc High at 0, Low at 1..2; at exit r2 Low
;; expect-pc-high: 0
;; expect-low: r2
jne r1, 0, +-1          ; 0 -> 0 while (h != 0) {}
mov r2, 1               ; 1
exit
