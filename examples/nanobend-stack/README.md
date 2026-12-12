# NanoBend stack: standalone review fixtures

Run from the top of this checkout on Linux. Pass a Git checkout containing the pinned official Kindelia commit `aaab3885fac667a4f2606f9607d361f1d379633d`, or opt in to another commit with the optional third argument. Use a trusted upstream ref: the harness compiles and executes code from that checkout. The runner prints the resolved commit and emitter blob IDs, verifies the extracted file, and only builds temporary copies. Without a ref, it checks the fixed aaab388 emitter blob (fetch it into the upstream checkout first).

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

Six small programs cover a tail call, a non-tail call, pair decomposition, sibling calls, a ten-argument sum and a two-arm branch. Input 41 returns 42 in each. Work expectations are specific to the emitter revision.

| Emitter | Work on input 41, in fixture order | Sixth, input 42 |
|---|---|---|
| 62dbe3f (historical) | 4, 5, 7, 7, 47, 14 | value 44, work 13 |
| aaab388 | 4, 12, 8, 21, 56, 25 | value 44, work 24 |

Both selections check the final linked destination, frame adjustment and link save/restore for 19 direct transfers (5 calls, 5 tails and 9 returns). Only the matching host executes the code. Under aaab388, the sixth program has offsets 4 and 5 words on its two arms. The outer tail call reserves one slot before its nested argument is evaluated on the plus arm. The page-test ends are 48 and 56 bytes from the current frame base. Both non-tail calls hand zero pairs.

The same fixture checks the minus-first layout of two non-destructuring arms at source weights 904 and 1,503. Two extra placements of the first, unchanged program set the initial source-weight counter so the second function enters at 131,071 or 131,072. Total work is 4 or 311. Only the weight is seeded: the file remains small and both native calls are direct branches. This exercises one entry threshold. Page crossings, plus-first arms, far arms/returns and all compiler paths remain outside these fixtures.

`StackLaws.bend` and `PROOF.bend` are the historical conditional certificate and its model tests. Their mathematical statements are distinct from the current protocol conformance assertions.

## Native CI at aaab388

The December 8 run checked harness `b22c819e4031f763a22ad0a7da734ac9326c74e0` against upstream `aaab3885fac667a4f2606f9607d361f1d379633d` and emitter blob `348757ccc3d5e4feb2a35838b958eec95f0f19ba`. Each runner executed its host backend and inspected the linked instructions and compiler events for both backends. [Run 48165442144](https://github.com/jhvaranda/Kindelia/actions/runs/48165442144) · [Linux x86-64](https://github.com/jhvaranda/Kindelia/actions/runs/48165442144/job/147828954625) · [Linux AArch64](https://github.com/jhvaranda/Kindelia/actions/runs/48165442144/job/147828955265)

On both hosts, all six programs matched the values and work in the aaab388 row above. Each backend passed the 19 linked transfer checks. The seeded entry placements used 4 and 311 work respectively on each native host. The run covers these programs and placements. The Bend verdict below applies to the historical model.

## Historical native CI for all six fixtures

The [December 7 native CI](https://github.com/jhvaranda/Kindelia/actions/runs/47734419395) ran the exact fixture code from `57b292d` against the pinned `62dbe3f` emitter. All six fixtures passed on both [Linux x86-64](https://github.com/jhvaranda/Kindelia/actions/runs/47734419395/job/146351002088) and [Linux AArch64](https://github.com/jhvaranda/Kindelia/actions/runs/47734419395/job/146351001846), with identical values and work counts, including both inputs to the sixth case. Each emitter selection passed 19 linked transfer checks (five calls, five tail transfers, nine returns). Both Bend files passed `--check-only` on Bend 2.0.40 under the 62dbe3f pin; the independent verdict below is historical. This is conformance evidence for the exercised paths, not a general stack proof.

## Historical CI for the original five fixtures

Upstream: `f26054d`. [One CI run with all three jobs](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423) on the isolated test branch.

| Check | Environment | Result |
| --- | --- | --- |
| [Native x86-64](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423/job/145910229034) | Ubuntu 24.04, GCC 13.3.0 | Five programs return 42; work: 4, 5, 7, 7, 47 |
| [Native AArch64](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423/job/145910229172) | Ubuntu 24.04, GCC 13.3.0 | Same results and work; both backend emission checks pass |
| [BendTT](https://github.com/jhvaranda/Kindelia/actions/runs/47595134423/job/145910229220) | Bend 2.0.40, Lean 4.34.0 | `--verdict` passed for both files: two arithmetic laws and six model cases |

The first ARM64 run found an issue in the test harness: the foreign x86 build was still conditional on the host preprocessor macro. The harness now selects both backends explicitly without changing the upstream emitter. Native code is only executed on the matching host. The ARM64 result and the BendTT verdict are regression evidence; neither proves `LoweringFits` for both actual backends over all accepted programs.

The optional `actions-native.yml.example` illustrates a two-runner matrix; it does not enable a workflow in this PR. The native CI evidence comes from branch-filtered workflows in the fork.
