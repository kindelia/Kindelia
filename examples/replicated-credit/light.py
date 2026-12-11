"""Local payload experiment on #338. Run python3 examples/replicated-credit/light.py."""
import hashlib
import os
from pathlib import Path
import statistics
import subprocess
import tempfile
import time
from dataclasses import dataclass

ROOT = Path(__file__).resolve().parents[2]
START, LEVEL, NOW = 1000, 3, 10000
MODES = ("compact", "header", "body", "target")


def num(data):
    return int.from_bytes(data, "little")


def u64(n):
    return n.to_bytes(8, "little")


def sha(data):
    return hashlib.sha3_256(data).digest()


def block_id(head):
    return sha(sha(head[:40] + head[48:]) + head[40:48])


def difficulty(height, parent_time):
    q, r = divmod(height - ((parent_time - START) // 4), 1024)
    exp = LEVEL + q - 10
    m = 1024 + r
    d = m << exp if exp >= 0 else max(1, m >> -exp)
    return d, (1 << 127 if exp > 116 else d)


def packed(body):
    return body[:80] + sha(b"P\1" + sha(body[112:]) + body[80:112])


@dataclass(frozen=True)
class Point:
    ident: bytes
    height: int
    stamp: int
    work: int


class TooEarly(Exception):
    """A clock-dependent deferral."""


def advance(parent, head, advertised, now=NOW):
    assert head[:32] == parent.ident and block_id(head) == advertised
    stamp = num(head[32:40])
    assert parent.stamp <= stamp
    d, weight = difficulty(parent.height + 1, parent.stamp)
    assert num(advertised) * d < 2**256
    if stamp > now + 8:
        raise TooEarly
    return Point(advertised, parent.height + 1, stamp, (parent.work + weight) % 2**128)


def account(tree, addr, witness):
    def take(n):
        nonlocal witness
        assert len(witness) >= n
        part, witness = witness[:n], witness[n:]
        return part

    leaf, other, entry, n = num(take(8)), take(32), take(32), num(take(8))
    assert leaf in (0, 1) and n <= 256
    if not leaf:
        assert n == 0 and tree == sha(b"S\0") and not witness
        return None, n
    hops = []
    for _ in range(n):
        bit = num(take(8))
        assert bit < 256 and (not hops or bit > hops[-1][0])
        assert ((num(sha(addr)) ^ num(sha(other))) >> bit) & 1 == 0
        hops.append((bit, take(32)))
    at = sha(b"S\1" + other + entry)
    for bit, sibling in reversed(hops):
        pair = sibling + at if (num(sha(addr)) >> bit) & 1 else at + sibling
        at = sha(b"S\2" + u64(bit) + pair)
    assert at == tree
    value = None
    if other == addr:
        raw = take(40)
        assert sha(b"E\0" + raw) == entry
        value = (num(raw[:8]), raw[8:])
    assert not witness
    return value, n


class Client:
    def __init__(self, mode, anchor):
        self.mode = mode
        self.points = {anchor.ident: anchor}
        self.objects = {}
        self.best = anchor
        self.sync_complete = False

    def sync(self, peers, now=NOW):
        self.sync_complete = False
        size = checks = 0
        complete = True
        online = 0
        for peer in peers:
            if peer is None:
                continue
            tip, records, _ = peer
            size += len(tip)  # tip advertisement from each online peer
            online += 1
            cursor = tip
            pending = []
            while cursor not in self.points:
                raw = records.get(cursor)
                if raw is None:
                    complete = False
                    break
                size += len(raw)
                if self.mode == "body":
                    assert 120 <= len(raw) <= 16504
                    head = packed(raw)
                else:
                    assert len(raw) == (144 if self.mode == "header" else 112)
                    head = raw
                pending.append((cursor, head, raw))
                cursor = head[:32]
            else:
                parent = self.points[cursor]
                for ident, head, raw in reversed(pending):
                    try:
                        parent = advance(parent, head, ident, now)
                    except TooEarly:
                        complete = False
                        break
                    self.points[ident] = parent
                    self.objects[ident] = raw
                    checks += 1
                    if parent.work > self.best.work:
                        self.best = parent
        self.sync_complete = bool(online and complete)
        return size, checks, self.sync_complete

    def verify(self, ident, addr, proof):
        raw = self.objects[ident]
        if self.mode == "compact":
            txroot, proof = proof[:32], proof[32:]
        if self.mode == "target":
            length = num(proof[:8])
            assert 120 <= length <= 16504
            body, proof = proof[8:8 + length], proof[8 + length:]
            assert packed(body) == raw
            raw = body
        tree, book, path = proof[:32], proof[32:64], proof[64:]
        post = sha(b"G\1" + tree + book)
        if self.mode == "compact":
            assert raw[80:] == sha(b"P\1" + txroot + post)
        elif self.mode == "header":
            assert raw[112:] == post
        else:
            assert raw[80:112] == post
        return account(tree, addr, path)

    def query(self, peers, ident, addr):
        if ident not in self.objects:
            return "unavailable", None, 0, 0
        for peer in peers:
            if peer:
                proof = peer[2].get((ident, addr))
                if proof is not None:
                    value, hops = self.verify(ident, addr, proof)
                    if ident != self.best.ident:
                        observation = "historical"
                    else:
                        observation = "observed" if self.sync_complete else "stale"
                    return observation, value, len(proof), hops
        return "unavailable", None, 0, 0


def build(tmp):
    exe = tmp / "credit"
    subprocess.run([os.environ.get("CC", "cc"), "-O2", "-std=gnu11", "-pthread",
                    "-DKIND_POST_STATE_V1", "-I", ROOT / "clang",
                    ROOT / "examples/replicated-credit/credit.c", "-lm", "-o", exe], check=True)
    a, b = tmp / "a", tmp / "b"
    a.mkdir()
    b.mkdir()

    def cmd(folder, *args, stamp=START):
        return subprocess.check_output([exe, *args], cwd=folder,
                env={**os.environ, "CREDIT_LEVEL": "3", "CREDIT_TIME": str(stamp)})

    who = {s: cmd(a, "address", s) for s in ("claimant", "claimant/1", "payout")}
    voucher, spend = cmd(a, "voucher"), cmd(a, "spend")
    marker = sha(b"kindelia-job-v1\0" + sha(b"job: seven squared") +
                 sha(b"49") + sha(voucher) + who["payout"])
    who["marker"] = marker
    receipt = cmd(a, "receipt", marker.hex())
    blocks, openings = {}, {}

    def snapshot(folder, label, stamp, order=None):
        if order:
            (folder / "order").write_bytes(order)
        block = cmd(folder, "mine", "0", *(["order"] if order else []), stamp=stamp)
        assert cmd(folder, "header") == packed(block)
        if order:
            assert block[112:] == u64(1) + order
        blocks[label] = block
        for name in ("claimant", "payout", "marker"):
            args = ("marker-opening", marker.hex()) if name == "marker" else ("opening", name)
            openings[label, who[name]] = cmd(folder, *args)

    snapshot(a, "G", START)
    (b / "genesis").write_bytes(blocks["G"])
    cmd(b, "add", "genesis")
    snapshot(a, "A1", 1001, voucher)
    snapshot(a, "A2", 1002, spend)
    snapshot(a, "A3", 1003, receipt)
    for i in range(1, 5):
        snapshot(b, "B" + str(i), 9191 + i)
    return blocks, openings, who, {"A1": voucher, "A2": spend, "A3": receipt}


def views(mode, bodies, openings):
    # Separate consensus counterfactual: parent IDs and PoW change at every height.
    heads, objects = {}, {}
    for label, body in bodies.items():
        head = packed(body)
        if mode == "header":
            i = int(label[1:]) if label != "G" else 0
            prev = label[0] + str(i - 1) if i > 1 else "G"
            parent = block_id(heads[prev]) if i else bytes(32)
            last = num(heads[prev][32:40]) if i else START
            head = parent + body[32:80] + sha(body[112:]) + body[80:112]
            d, _ = difficulty(i, last)
            nonce = 0
            while num(block_id(head)) * d >= 2**256:
                nonce += 1
                head = head[:40] + u64(nonce) + head[48:]
        heads[label] = head
        objects[label] = body if mode == "body" else head

    ids = {k: block_id(v) for k, v in heads.items()}
    pin = ("43c8339cad23d0c18443cfec2b649c98470cf8f94fa7ce3999610f82de046a03"
           if mode == "header" else
           "779fa3fec66794e631f2eb9f15c96b1b0d06132535e1a97f5360ab4a567db316")
    genesis = Point(bytes.fromhex(pin), 0, START, 8)
    assert genesis == advance(Point(bytes(32), -1, START, 0), heads["G"], ids["G"])

    def peer(labels):
        records = {ids[k]: objects[k] for k in labels}
        def response(k, p):
            if mode == "target":
                return u64(len(bodies[k])) + bodies[k] + p[32:]
            return p if mode == "compact" else p[32:]

        proofs = {(ids[k], addr): response(k, p)
                  for (k, addr), p in openings.items() if k in labels}
        return ids[labels[-1]], records, proofs

    return genesis, ids, peer


def experiment(mode, args):
    bodies, openings, who, orders = args
    anchor, ids, peer = views(mode, bodies, openings)
    stale, paid = peer(["G"]), peer(["G", "A1"])
    current = peer(["G", "A1", "A2", "A3"])
    rival = peer(["G", "B1", "B2", "B3", "B4"])
    boot, resume = [stale, paid], [rival, current]

    def trial():
        c = Client(mode, anchor)
        results = []
        for peers, label, name, amount in ((boot, "A1", "claimant", 10000),
                                            (resume, "A3", "marker", 1)):
            begin = time.perf_counter_ns()
            data, checks, ok = c.sync(peers)
            assert ok and c.best.ident == ids[label]
            state, value, proof, hops = c.query(peers, ids[label], who[name])
            assert state == "observed" and value == (amount, who[name])
            results.append((data, checks, proof, hops, (time.perf_counter_ns()-begin)/1000))
        return c, results

    samples = [trial()[1] for _ in range(101)]
    c, _ = trial()
    for i, phase in enumerate(("boot", "resume")):
        data, checks, proof, hops, _ = samples[0][i]
        us = statistics.median(row[i][-1] for row in samples)
        print(f"{mode:7} {phase:6} {data:6} {proof:5} {data+proof:6} "
              f"{checks:3} {hops:3} {us:8.1f}")

    # Optional application check: the wallet holds each signed single-Tx order.
    # Compare the complete list commitment, then check the intended account effect.
    for label, name, amount in (("A1", "claimant", 10000), ("A2", "payout", 6928),
                                ("A3", "marker", 1)):
        ident, addr = ids[label], who[name]
        proof = current[2][ident, addr]
        assert c.verify(ident, addr, proof)[0] == (amount, addr)
        if mode == "compact":
            txroot = proof[:32]
        elif mode == "header":
            txroot = c.objects[ident][80:112]
        elif mode == "target":
            body = proof[8:8 + num(proof[:8])]
            txroot = sha(body[112:])
        else:
            txroot = sha(c.objects[ident][112:])
        assert txroot == sha(u64(1) + orders[label])

    assert c.points[ids["B4"]].work == 22 and c.best.work == 32
    assert c.query(resume, ids["A2"], who["payout"])[:2] == ("historical", (6928, who["payout"]))
    assert c.query(resume, ids["A3"], who["claimant"])[1] == (0, who["claimant/1"])
    assert c.query(resume, ids["B4"], who["claimant"])[:2] == ("historical", None)
    assert c.query(boot, ids["A1"], who["claimant"])[0] == "historical"
    try:
        c.verify(ids["A3"], who["claimant"], paid[2][ids["A1"], who["claimant"]])
    except AssertionError:
        pass
    else:
        raise AssertionError("old proof accepted at A3")
    assert c.query([rival, (current[0], current[1], {})], ids["A3"], who["marker"])[0] == "unavailable"
    saved = paid[2][ids["A1"], who["claimant"]]
    assert c.sync([None, None]) == (0, 0, False)
    assert c.verify(ids["A1"], who["claimant"], saved)[0] == (10000, who["claimant"])
    fresh = Client(mode, anchor)
    broken = [(p[0], {p[0]: p[1][p[0]]}, {}) for p in resume]
    partial_bytes, checks, complete = fresh.sync(broken)
    assert not complete and checks == 0 and fresh.best == anchor
    print(f"  {mode}: A1 historical proof {c.query(boot, ids['A1'], who['claimant'])[2]} B;"
          f" missing proof 0 B; offline 0 B; incomplete sync {partial_bytes} B / 0 PoW")
    slow = Client(mode, anchor)
    assert not slow.sync([rival], now=1000)[2] and slow.best == anchor
    assert slow.sync([rival], now=NOW)[2] and slow.best.ident == ids["B4"]
    assert fresh.query(broken, ids["A3"], who["marker"])[0] == "unavailable"
    # The old service is down. A separate header source and witness source
    # can complete the observation, but neither alone establishes freshness.
    sleeper = Client(mode, anchor)
    assert sleeper.sync(boot)[2]
    assert sleeper.sync([None, None]) == (0, 0, False)
    assert sleeper.query([paid], ids["A1"], who["claimant"])[:2] == (
        "stale", (10000, who["claimant"]))
    assert not sleeper.sync([broken[1], None])[2]
    assert sleeper.query([paid], ids["A1"], who["claimant"])[0] == "stale"
    header_only = (current[0], current[1], {})
    witness_only = (current[0], {}, current[2])
    assert sleeper.sync([header_only, None])[2]
    assert sleeper.query([header_only], ids["A3"], who["marker"])[0] == "unavailable"
    assert sleeper.query([witness_only], ids["A3"], who["marker"])[:2] == (
        "observed", (1, who["marker"]))
    assert sleeper.query([paid], ids["A1"], who["claimant"])[0] == "historical"
    # Two equal-work tips: the first seen stays selected.
    ties = [paid, peer(["G", "B1"])]
    for pair in (ties, ties[::-1]):
        fresh = Client(mode, anchor)
        assert fresh.sync(pair)[2] and fresh.best.ident == pair[0][0]


if __name__ == "__main__":
    if not __debug__:
        raise SystemExit("requires enabled assertions")
    with tempfile.TemporaryDirectory() as folder:
        args = build(Path(folder))
        print("body sizes", {k: len(v) for k, v in args[0].items()})
        print("optional signed orders (wallet already holds)", {k: len(v) for k, v in args[3].items()})
        print("format  phase    sync proof  total PoW hops median_us")
        for mode in MODES:
            experiment(mode, args)
        print("PASS: current, historical, stale, nonmembership, missing, offline, incomplete, ties")
