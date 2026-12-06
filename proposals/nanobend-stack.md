# Check NanoBend frame displacements against paid work

**Scope:** a review proposal and standalone regression fixtures for SPEC §13, gap 2. No change to transaction validity, work prices, opcodes, or production code.

The C backend runs generated code in a bounded FLOW region. Before freezing V1, we should establish that a valid run cannot end differently just because one backend touches beyond that region. [#334](https://github.com/kindelia/Kindelia/pull/334) gives a stack bound for an abstract trace, assuming spending rates. This proposal tests a different link: what the compiler retains and what the lowered instructions touch. Its sufficient bound below is independent of the coefficients used in #334; it neither replaces that theorem nor proves its hypotheses. [#336](https://github.com/kindelia/Kindelia/pull/336) concerns the Bend model and proof tooling, not that link to native code.

## Proof obligation

For every reachable prefix, including a prefix before an unsuccessful debit:

- A suspended non-tail caller retains at most three 8-byte words per unit of work already charged directly on that activation's successful path. Pending work and work paid by children do not count. A tail transfer preserves the frame base and starts the new activation's accounting there.
- Every FLOW access, including implicit returns and the full width of each access, stays in the fixed root area or within the 128 MiB local interval above its active frame base. This concerns FLOW only; the host C stack has a separate obligation.

Distinct suspended activations cannot reuse each other's debits. At most one displacement per suspended activation is live. Summing the displacements along the active path and reserving one local interval gives a sufficient exclusive extent of `16 + 24 × 2^28 + 2^27 = 6,576,668,688` bytes, below the 8 GiB FLOW limit. This is conditional, not a measured peak or a verified universal bound.

The short Bend model states the per-step obligation, and the checked laws establish its numerical headroom. Still needed: a proof for the actual emitted control flow and both sets of lowered addresses, including implicit operands, branch joins, spills, argument moves, stubs, and helper boundaries. If the candidate invariant is too strong, improve the certificate or the emitter without changing consensus. Keep the spec gap open until the proof covers both backends.

See [the examples and checks](../examples/nanobend-stack/README.md).
