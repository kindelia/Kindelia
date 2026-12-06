# NanoBend stack: standalone review fixtures

Run from the top of this checkout on Linux. The last argument is a Git checkout containing the pinned official Kindelia commit `f26054df9c9fa440e6b940c28e9365eec4f4b0e5` (this branch already contains it). The runner extracts the reference C file from Git and verifies its blob ID. It only builds temporary copies.

```sh
# Choose the architecture of this machine or VM.
bash examples/nanobend-stack/run-native.sh x86_64 .
# On a native ARM64 machine:
bash examples/nanobend-stack/run-native.sh aarch64 .

bend examples/nanobend-stack/StackLaws.bend --check-only
bend examples/nanobend-stack/PROOF.bend --check-only
```

The five small programs are embedded in `check_emitter.py`: a tail call, a non-tail call, pair decomposition, two sibling calls, and a ten-argument sum. All should return 42 with respective work counts 4, 5, 7, 7 and 47. The harness also checks the respective call/tail/return instruction bytes for one fixed displacement and compares emitter records across backend selections. Only the host-matching backend is executed. These examples do not connect to a node or submit transactions.

`StackLaws.bend` declares `LoweringFits`, a proof obligation to instantiate with concrete backend semantics, and proves two finite arithmetic laws. `PROOF.bend` checks six positive and negative inputs to the abstract predicate, including the end of a local access. These are not tests of an out-of-bounds native program. The C harness observes selected emission events and explicit load/save indexes, not an exhaustive dynamic trace or a proof of the compiler. An emitted slot index is not a measured stack peak.

**Verified here:** five native Linux x86-64 controls (GCC 14.2.0), AArch64 emission and compiler events on the x86-64 host, and the normal Bend 2.0.40 checker. **Not verified here:** native AArch64 execution or the independent BendTT verdict. The optional `actions-native.yml.example` shows a manually dispatched two-runner matrix; it does not enable a GitHub workflow.
