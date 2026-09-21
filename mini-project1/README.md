eBPF Value Analysis
===================
By Simon Lykke Andersen, Asbjørn Birkelund and Rasmus Kiel

How to run the program and tests
--------------------------------
This command runs our project and analyses an eBPF program, printing for each program point 
the possible value of each register if anything is known. (An interval $[a,a]$ is simply printed as $a$)
```
cabal run mini-project1 -- <eBPF-FILE>
```

This command runs our property based tests, testing each property with 100 examples.
```
cabal test
```

This command runs our property based tests, testing each property with a set number of examples:
```
cabal test --test-options="--quickcheck-tests=SOME_OTHER_NUMBER"
```