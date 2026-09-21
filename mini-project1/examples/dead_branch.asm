;; Demonstrates the Assert-hits-Bottom precision fix: the jgt below can never be taken
;; (r0 is exactly 5, never > 10), so the "taken" edge is provably dead code. Before
;; evaluateTransition collapsed a Bottom-narrowing to emptyState, that dead edge still
;; contributed a (wrongly reachable) state where r1 = 1000 to the exit label, joining
;; against the real path's r1 = 99 and widening r0's final interval to [99,1000].
;; With the fix, the dead edge vanishes and r1 comes out exactly 99 at exit.
    mov r0, 5
    mov r1, 7
    jgt r0, 10, +2
    mov r1, 99
    ja +1
    mov r1, 1000
    exit
