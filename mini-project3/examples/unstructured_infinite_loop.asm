;; Unstructured: if (h) loop forever; l = 1
;; Label 1 can never reach an exit, so (as a greatest fixpoint) every label post-dominates
;; it, including label 2. Then label 2 post-dominates the branch and isn't control
;; dependent on h. Reaching label 2 does reveal h == 0, but that is a termination
;; channel, which this analysis doesn't track. Side effect: label 0 ends up control
;; dependent on itself (like a loop head), so the branch itself gets a High pc.
;; run: --regs 1
;; expect: pc High at 0..1, Low at 2..3; at exit r2 Low
;; expect-pc-high: 0 1
;; expect-low: r2
jeq r1, 0, +1           ; 0 -> 2
ja -1                   ; 1 -> 1 spins forever
mov r2, 1               ; 2
exit
