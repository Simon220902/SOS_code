Mistake in `src/Ebpf/FixpointSolver.hs` in the function `solveHelper`:
The way we handled the `entryLabel` means widening never happens for the entry label and it could in principle be e.g. a loop-head.
This can be fixed by replacing:
```haskell
      newState
        | label == entryLabel        = bigUnion [entryState, fresh]
        | visitCount > length labels = widenState oldState fresh
        | otherwise                   = bigUnion [oldState, fresh]
```
with
```haskell
      incoming = if label == entryLabel then bigUnion [entryState, fresh] else fresh
      newState
        | visitCount > limit = widenState oldState incoming
        | otherwise          = bigUnion [oldState, incoming]
```
