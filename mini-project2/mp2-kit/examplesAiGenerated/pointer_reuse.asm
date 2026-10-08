;; pointer_reuse: read-modify-write through an arbitrary pointer r5.
;; Unsafe; both accesses keep their checks (the analysis does not learn
;; from the first access that r5 lies in the region).
;; expected (value analysis): check kept
    ldxw r0, [r5+0]     ; 0
    add r0, 1           ; 1
    stxw [r5+0], r0     ; 2
    exit                ; 3
