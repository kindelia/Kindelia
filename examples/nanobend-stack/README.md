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

## Verified runs

Upstream: `f26054d`. [One CI run with all three jobs](${url}) on the isolated test branch.

| Check | Environment | Result |
| --- | --- | --- |
| [Native x86-64](${url}/job/145910229034) | Ubuntu 24.04, GCC 13.3.0 | Five programs return 42; work: 4, 5, 7, 7, 47 |
| [Native AArch64](${url}/job/145910229172) | Ubuntu 24.04, GCC 13.3.0 | Same results and work; both backend emission checks pass |
| [BendTT](${url}/job/145910229220) | Bend 2.0.40, Lean 4.34.0 | `--verdict` passed for both files: two arithmetic laws and six model cases |

The first ARM64 run found an issue in the test harness: the foreign x86 build was still conditional on the host preprocessor macro. The harness now selects both backends explicitly without changing the upstream emitter. Native code is only executed on the matching host. The ARM64 result and the BendTT verdict are regression evidence; neither proves `LoweringFits` for both actual backends over all accepted programs.

The optional `actions-native.yml.example` illustrates a two-runner matrix; it does not enable a workflow in this PR. The evidence above came from a branch-filtered workflow in the fork.
