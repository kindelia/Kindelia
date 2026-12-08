# NanoBend stack: standalone review fixtures

Run from the top of this checkout on Linux. Pass a Git checkout containing the pinned official Kindelia commit `62dbe3f1a923b122ef625798a515e7dc30d3e32a`, or opt in to another commit with the optional third argument. Use a trusted upstream ref: the harness compiles and executes code from that checkout. The runner prints the resolved commit and emitter blob IDs, verifies the extracted file, and only builds temporary copies. Without a ref, it still checks the original fixed emitter blob.

```sh
# Choose the architecture of this machine or VM.
bash examples/nanobend-stack/run-native.sh x86_64 .
# On a native ARM64 machine:
bash examples/nanobend-stack/run-native.sh aarch64 .
# Check a trusted updated upstream checkout; use a full commit ID in CI.
bash examples/nanobend-stack/run-native.sh x86_64 /path/to/upstream main

bend examples/nanobend-stack/StackLaws.bend --check-only
bend examples/nanobend-stack/PROOF.bend --check-only
```

The first five small programs are embedded in `check_emitter.py`: a tail call, a non-tail call, pair decomposition, two sibling calls, and a ten-argument sum. All should return 42 with respective work counts 4, 5, 7, 7 and 47. The harness also checks the respective call/tail/return instruction bytes for one fixed displacement and compares emitter records across backend selections. Only the host-matching backend is executed. These examples do not connect to a node or submit transactions.

A sixth program chooses between two arms. Each suspends a frame by four words
after a seven-unit debit on its own path. One arm returns after its call;
the other makes a tail transfer after its call. Input 41 returns 42 for 14
work, and input 42 returns 44 for 13 work. On AArch64 both arms must start
with the parent's unsaved link register, independent of emission order.

For these six programs the harness records the actual code_emit transfers,
reads the instruction bytes after local relocation and checks the destination,
frame adjustment, link save/restore and return against small, direct ISA
forms. On x86-64, CALL implicitly pushes eight bytes and RET pops them. On
AArch64, BL writes LR and a linked frame uses its first eight-byte slot.
The observations of payment are compiler events. This test does not decode
the machine debit branches, certify the full control-flow graph, or cover
helper stacks, far branches, other widths, argument moves or every access.

`StackLaws.bend` declares `LoweringFits`, a proof obligation to instantiate with concrete backend semantics, and proves two finite arithmetic laws. `PROOF.bend` checks six positive and negative inputs to the abstract predicate, including the end of a local access. These are not tests of an out-of-bounds native program. The C harness observes selected emission events and explicit load/save indexes, not an exhaustive dynamic trace or a proof of the compiler. An emitted slot index is not a measured stack peak.

## Current upstream check

The [current native CI](https://github.com/jhvaranda/Kindelia/actions/runs/47734419395) ran the exact fixture code from `57b292d` against the pinned `62dbe3f` emitter. All six fixtures passed on both [Linux x86-64](https://github.com/jhvaranda/Kindelia/actions/runs/47734419395/job/146351002088) and [Linux AArch64](https://github.com/jhvaranda/Kindelia/actions/runs/47734419395/job/146351001846), with identical values and work counts, including both inputs to the sixth case. Each emitter selection passed 19 linked transfer checks (five calls, five tail transfers, nine returns). Both Bend files passed `--check-only` on Bend 2.0.40 under the current pin; the independent verdict below is historical. This is conformance evidence for the exercised paths, not a general stack proof.

## Historical CI for the original five fixtures

Upstream: `f26054d`. [One CI run with all three jobs](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423) on the isolated test branch.

| Check | Environment | Result |
| --- | --- | --- |
| [Native x86-64](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423/job/145910229034) | Ubuntu 24.04, GCC 13.3.0 | Five programs return 42; work: 4, 5, 7, 7, 47 |
| [Native AArch64](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423/job/145910229172) | Ubuntu 24.04, GCC 13.3.0 | Same results and work; both backend emission checks pass |
| [BendTT](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423/job/145910229220) | Bend 2.0.40, Lean 4.34.0 | `--verdict` passed for both files: two arithmetic laws and six model cases |

The first ARM64 run found an issue in the test harness: the foreign x86 build was still conditional on the host preprocessor macro. The harness now selects both backends explicitly without changing the upstream emitter. Native code is only executed on the matching host. The ARM64 result and the BendTT verdict are regression evidence; neither proves `LoweringFits` for both actual backends over all accepted programs.

The optional `actions-native.yml.example` illustrates a two-runner matrix; it does not enable a workflow in this PR. The native CI evidence comes from branch-filtered workflows in the fork.
