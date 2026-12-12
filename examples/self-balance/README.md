# SelfBalance validation

PR head `5587ec9` was integrated on upstream `f549228`. C and Bend 2.0.40
agreed on balances and work in the valid read, mixed-call and price fixtures.
The read example ended with 40 coins in the contract and 40 in its state.
The legacy control matched unmodified upstream through height 8, including
the signed block bytes. These checks cover the listed fixtures.

| Work charged | 0 iterations | 1 | 64 | 1,024 |
| --- | ---: | ---: | ---: | ---: |
| SelfBalance | 216,451 | 219,041 | 387,331 | 2,971,011 |
| Legacy hash | 216,451 | 219,047 | 390,275 | 3,007,875 |

Each transaction had a budget of 4,194,304. To reproduce the valid read
example from the repository root, with Bend 2.0.40 on `PATH`:

```sh
repo=$PWD
lab=$repo/examples/self-balance
out=$(mktemp -d)
cc -std=gnu11 -O2 -pthread -DCHECK_BALANCE -I clang "$lab/fixture.c" -lm -o "$out/fixture"
python3 "$lab/cases.py" "$out" example
(cd "$out" && ./fixture 4 > c.trace && bend "$lab/Replay.bend" > bend.trace && diff -u c.trace bend.trace)
```

With Lean 4.34.0 on `PATH`, run `bend bend/PROOF.bend --verdict` from the
repository root. The kernel checked `balance_answer`, `balance_legacy`,
`balance_forward` and `balance_body` on the Bend semantics.

On upstream `60de2c1496d73a48c3595d8bb7d31bee430348ae`, run
`python3 examples/self-balance/verify.py` with Bend 2.0.40 on PATH.
The example checks signed C/Bend replays, legacy controls, and valid
budgets at the measured cost and one unit above. The 2,048-call final
transaction costs 5,482,715 for SelfBalance and 5,501,147 for legacy
Hash on this fixture. The ten upstream laws and four SelfBalance laws
are checked together with `bend bend/PROOF.bend --verdict`. The figures
in the table above belong to the earlier pin. At 60de2c1 each additional
iteration of the measured loop adds 2,605 work for SelfBalance and 2,614 for
legacy Hash. Admission sums **declared** work (cap 16,777,216) and declared
size (cap 16,384 bytes). The price fixture reserves the whole size allowance
for one transaction.

At upstream `0eaa065270532ff281eef3c4c574de7163bcce7e`, run
`python3 examples/self-balance/verify.py` and `bend bend/PROOF.bend --verdict`.
The 2,048-iteration transactions cost 5,759,142 work for SelfBalance and
5,777,574 for legacy Hash. The legacy Hash trace matched the upstream
control. In a separate production-node restart on a local network, both
clients reopened at checkpoint 64 and applied the signed payment at height
65. The contract balance and its saved value both reached 40. The Bend
launcher used the operating-system lock. Linux file-access events recorded
reads of the persisted Book and its index before the contract was queried.
