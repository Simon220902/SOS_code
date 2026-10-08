;; guard_zone_near: reads the word just below the data region, DB - 8.
;; Always a violation in P. With guard zones the address lies
;; in the guard zone, so the guard-zone analysis omits the check and the
;; access traps; otherwise the check must be kept.
;; expected (value analysis): check kept
    ldxw r0, [r1+-8]    ; 0
    exit                ; 1
