Mini-project part 1: Value analysis for eBPF
• Given:
• ebpf-tools: Haskell library and CLI for working with eBPF bytecode
• ebpf-cfg: starter code that demonstrates how to build a control-flow graph for an eBPF bytecode function
• You should document:
1. The abstract domain used to model integer values (all intervals, only finite intervals, …)
    Only finite intervals.
2. The way that the environment of registers and the memory Mem is modeled.
    R0-R10 (11 registers) of 8 bytes, Mem is 512 byte
    Do something smart wrt. looking at which are actually mentioned in the prog.
    Should we have only a single range...
    Or should we have a range for each byte?
    Basically single range... i.e. 
    Intially: Registers is a [0, 2^64-1] interval, memory is 512 [0, 2^8-1] intervals?
3. The abstract interpretation of expressions: memory lookup, binary operators, comparison operators (= , <, …)
4. How the flow equations are generated from the CFG representation of micro-eBPF
5. The iteration strategy used to solve the equations (naive, round-robin, work-set,...).
   Is extrapolation (widening, narrowing) used?


Questions:
- For `Load B8 r1 r2 Nothing`, will it then just overwrite the lower byte or the
  whole register, with zeroes except for the lower byte? And what should be the
  golden source of the semantics of the EBPF instructions be?
- What about alignment?
- What about overflow/underflow (they wrap also for 32-bit...): https://docs.kernel.org/bpf/standardization/instruction-set.html#arithmetic-instructions

- Approx. requirements for length of report etc...
