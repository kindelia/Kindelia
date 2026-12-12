"""Check two NanoBend emitter backends on small, successful programs (Linux x86-64 or AArch64)."""
from pathlib import Path
import hashlib
import platform
import struct
import subprocess
import sys
import tempfile

BLOB = "348757ccc3d5e4feb2a35838b958eec95f0f19ba"
HISTORICAL_BLOB = "2ea418e599f145546d2cdc2574c171f81fe3e570"

DRIVER = r'''
#include "emitter.c"

static void dump_span(const char *name, u32 begin) {
  printf("%s=", name);
  for (u32 i = begin; i < HERE; i++) printf("%02x", CODE[i]);
  putchar('\n');
}

static void sample_call_bytes(void) {
  u32 start = HERE;
  NOW.link = 0;
  asm_call(3, 0);
  dump_span("call", start);
  start = HERE;
  asm_tail(0);
  dump_span("tail", start);
  start = HERE;
  asm_ret();
  dump_span("ret", start);
}

static void dump_frames(void) {
  for (unsigned i = 0; i < frames_len; i++) {
    FrameSample s = frames[i];
    u32 target = s.kind == 'R' ? 0 : ADDR[s.tree];
    printf("frame %c %u %u %u %u ", s.kind, s.up, s.link, s.begin, target);
    for (u32 j = s.begin; j < s.end; j++) printf("%02x", CODE[j]);
    putchar('\n');
  }
}

int main(int argc, char **argv) {
  if (argc < 2 || argc > 3) return 2;
  const char *mode = argc == 3 ? argv[2] : "";
  const char *programs[] = {
    "inc : U64 → U64 = λx. [x + 1]; f : U64 → U64 = λx. inc(x);",
    "id : U64 → U64 = λx. x; f : U64 → U64 = λx. [id(x) + 1];",
    "addPair : U64 & U64 → U64 = λ! λx. λy. [x + y]; "
    "f : U64 → U64 = λx. addPair(x,1);",
    "id : U64 → U64 = λx. x; f : U64 → U64 = λx. [id(x) + id(1)];",
    "sum : U64 & U64 & U64 & U64 & U64 & U64 & U64 & U64 & U64 & U64 → U64 = "
    "λ! λa. λ! λb. λ! λc. λ! λd. λ! λe. λ! λf. λ! λg. λ! λh. λ! λi. λj. "
    "[a + [b + [c + [d + [e + [f + [g + [h + [i + j]]]]]]]]]; "
    "total : U64 → U64 = λx. sum(x,1,0,0,0,0,0,0,0,0);",
    "id : U64 → U64 = λx. x; "
    "branch : (⊤ | ⊤) & U64 → U64 = λ! λ{"
    "-: λ$ λx. [id(x) + 2]; +: λ$ λx. id([id(x) + 1])}; "
    "f : U64 → U64 = λ+x. branch([x == 41], x);"
  };
  book_init();
  if (!strcmp(argv[1], "bytes")) {
    sample_call_bytes();
    return 0;
  }
  unsigned i = (unsigned)atoi(argv[1]);
  if (i >= sizeof programs / sizeof *programs) return 2;
  u8 *entry = NULL;
  Def last = {0};
  FUEL = 512;
#if REVIEW_HISTORICAL
  LEFT = FUEL;
#else
  // Fixture 0: inc weighs 75 (addition) + 64 (end). Place f's entry
  // just below or exactly at the far-code threshold with the same tiny file.
  if (!strcmp(mode, "below")) AT = (1u << 17) - 139 - 1;
  if (!strcmp(mode, "edge"))  AT = (1u << 17) - 139;
#endif
  // Invoke the host C loader directly. Its normal stack-switch thunk would
  // execute target instructions. These files have no Book references.
  TYPES_LEN = 1;
  Load load = {programs[i], &entry, &last, 0};
  TRAPPED = 1;
  load_work(&load);
  TRAPPED = 0;
  if (load.ok) dump_frames(); // Local branch relocations are now resolved.
  load_shut();
  if (!load.ok || !entry) {
    fprintf(stderr, "%s\n", WHY);
    return 1;
  }
  printf("max_explicit_slot=%u\n", review_peak);
#if REVIEW_NATIVE
  Val result;
  if (!fun_call(entry, !strcmp(mode, "42") ? 42 : 41, &result)) return 1;
  printf("value=%llu work=%llu\n", result, 512 - FUEL);
#endif
  return 0;
}
'''

# A single simple frame instruction sequence with a 3-word caller displacement.
# x86 CALL pushes its return word. AArch64 BL sets LR and the caller saves LR.
EXPECTED = {
    "x86_64": ["488d642420e800000000488d6424e0", "e900000000", "c3"],
    "aarch64": ["7e0200f97362009100000094736200d1", "7e0240f900000014",
                "7e0240f9c0035fd6"],
}
TRACE = r'''
  if (op == OP_PAY) printf("pay=%u\n", a);
  if (op == OP_CAL) printf("call_up=%u\n", c);
  if (op == OP_TCL) printf("tail_pay=%u\n", c);
  if (op == OP_RET) printf("ret_pay=%u\n", b);
'''


def instrument(source, selectors, hook, backend, historical):
    arm, x86 = selectors
    source = (source.replace(arm, f"#if {int(backend == 'aarch64')}")
                    .replace(x86, f"#elif {int(backend == 'x86_64')}")
                    .replace(hook, TRACE + hook))
    if not historical:
        deep = "static u32 asm_deep(int64_t k) {"
        require(source.count(deep) == 2, "stack page test signature changed")
        source = source.replace(deep, deep + r' printf("page_test=%lld\n", (long long)k);')
        arm_order = "        u32 tag = TERMS[arm[i]].tag;"
        require(source.count(arm_order) == 1, "arm layout changed")
        source = source.replace(arm_order, arm_order + r'''
        printf("arm=%u weight=%u\n", i, AT);''')
    source = "static unsigned review_peak;\n" + source
    for function, reg in (("asm_load", "d"), ("asm_save", "s")):
        signature = f"static void {function}(u32 {reg}, u32 b, u32 i) {{"
        require(source.count(signature) == 2, "unexpected backend memory helpers")
        guard = r'if (b == FP && (u64)i >= GUARD) { fputs("unbounded flow slot\n", stderr); exit(1); }'
        source = source.replace(signature, signature + "\n  " + guard + "\n  if (b == FP && i > review_peak) review_peak = i;")
    # Record the span of each transfer chosen by code_emit. Capture the incoming
    # link state before asm_call can change it. Only the temporary copy is edited.
    signature = "static void code_emit(u32 op,"
    require(source.count(signature) == 1, "code_emit signature changed")
    source = source.replace(signature, FRAME_LOG + signature)
    for call, args in [("asm_call(c, a);", "'C', c, a"),
                       ("asm_tail(a);", "'T', 0, a"),
                       ("asm_ret();", "'R', 0, 0")]:
        anchor = "      " + call
        require(source.count(anchor) == 1, f"unexpected transfer site: {call}")
        source = source.replace(anchor, "      { frame_begin(" + args + "); " +
                                call + " frames[frames_len - 1].end = HERE; }")
    return source


FRAME_LOG = r'''
typedef struct { char kind; u32 up, tree, link, begin, end; } FrameSample;
static FrameSample frames[64];
static u32 frames_len;
static void frame_begin(char kind, u32 up, u32 tree) {
  if (frames_len >= 64 || (tree & BOOKED)) exit(2); // small, single-file fixtures
  frames[frames_len++] = (FrameSample){kind, up, tree, NOW.link, HERE, 0};
}
'''


def linked_frame(backend, line):
    """Independent encoding oracle for the direct, small-offset fixture forms."""
    _, kind, up, link, start, target, raw = line.split()
    up, link, start, target = map(int, (up, link, start, target))
    if backend == "x86_64":
        # LEA accounts for the implicit 8-byte write by CALL, undone by RET.
        if kind == "R":
            expected = b"\xc3"
        else:
            delta = 8 * (up + 1)
            require(kind == "T" or delta < 128, "fixture needs a wide LEA")
            adjust = bytes.fromhex("48 8d 64 24")
            before = adjust + bytes([delta]) if kind == "C" else b""
            after = adjust + bytes([256 - delta]) if kind == "C" else b""
            next_pc = start + len(before) + 5
            opcode = b"\xe8" if kind == "C" else b"\xe9"
            expected = before + opcode + struct.pack("<i", target - next_pc) + after
    else:
        # X19 is the active base. The first nested call saves LR in word zero.
        # A linked return or tail transfer restores LR from that same word.
        words = []
        if kind == "C" and not link:
            words.append(0xF900027E)
        if kind != "C" and link:
            words.append(0xF940027E)
        if kind == "R":
            words.append(0xD65F03C0)
        else:
            offset = 8 * up
            require(offset < 4096, "fixture needs a wide adjustment")
            if kind == "C" and offset:
                words.append(0x91000273 | offset << 10)
            relative = target - (start + 4 * len(words))
            require(relative % 4 == 0 and -(1 << 27) <= relative < 1 << 27,
                    "fixture needs a far branch")
            branch = 0x94000000 if kind == "C" else 0x14000000
            words.append(branch | ((relative // 4) & 0x03FFFFFF))
            if kind == "C" and offset:
                words.append(0xD1000273 | offset << 10)
        expected = struct.pack("<" + "I" * len(words), *words)
    require(bytes.fromhex(raw) == expected,
            f"{backend} {kind} at {start}: got {raw}, expected {expected.hex()}")
    return kind, up, link


def run(*args):
    return subprocess.check_output(args, text=True).splitlines()


def require(ok, message):
    if not ok:
        raise RuntimeError(message)


def main():
    host = platform.machine()
    require(platform.system() == "Linux" and host in EXPECTED,
            "This driver expects Linux x86-64 or AArch64 for the native control.")
    source_path = Path(sys.argv[1])
    data = source_path.read_bytes()
    ident = hashlib.sha1(b"blob " + str(len(data)).encode() + b"\0" + data).hexdigest()
    expected_blob = sys.argv[2] if len(sys.argv) > 2 else BLOB
    require(ident == expected_blob, f"unexpected source blob {ident}; expected {expected_blob}")
    historical = ident == HISTORICAL_BLOB
    source = data.decode()
    selectors = ("#if defined(__aarch64__)", "#elif defined(__x86_64__)")
    hook = "  u32 code[5] = {op, a, b, c, d};"
    require(all(source.count(anchor) == 1 for anchor in (*selectors, hook)), "source anchors changed")
    traces = {}
    with tempfile.TemporaryDirectory() as tmp:
        wd = Path(tmp)
        driver = wd / "driver.c"
        exe = wd / "test"
        driver.write_text(DRIVER)
        for backend, expected in EXPECTED.items():
            native = int(backend == host)
            variant = instrument(source, selectors, hook, backend, historical)
            (wd / "emitter.c").write_text(variant)
            subprocess.run(["cc", "-std=gnu11", "-O2", f"-DREVIEW_NATIVE={native}",
                            f"-DREVIEW_HISTORICAL={int(historical)}",
                            str(driver), "-o", str(exe)], check=True)
            actual = run(exe, "bytes")
            require(actual == [f"{name}={value}" for name, value in
                               zip(("call", "tail", "ret"), expected)], str(actual))
            print(f"{backend} frame bytes OK (up=3)")
            traces[backend] = []
            observed = []
            costs = (4, 5, 7, 7, 47, 14) if historical else (4, 12, 8, 21, 56, 25)
            offsets = ((), (2,), (), (2, 3), (), (4, 4)) if historical else (
                (), (2,), (), (2, 4), (), (4, 5))
            for index, cost in enumerate(costs):
                rows = run(exe, str(index))
                transfers = [r for r in rows if r.startswith("frame ")]
                require(transfers, f"no linked frame records in fixture {index}")
                frames = [linked_frame(backend, r) for r in transfers]
                observed.extend(frames)
                rows = [r for r in rows if not r.startswith("frame ")]
                calls = tuple(up for kind, up, _ in frames if kind == "C")
                require(calls == offsets[index], f"fixture {index} frame offsets: {calls}")
                if not historical:
                    # Each non-tail call in these files hands zero pairs.
                    ends = [int(r.split("=")[1]) for r in rows if r.startswith("page_test=")]
                    require(ends == [8 * (up + 2) for up in offsets[index]],
                            f"fixture {index} stack page test offsets: {ends}")
                if index == 5:
                    if not historical:
                        # id ends at 64; branch entry hands one pair (+307);
                        # match weighs 533. The minus arm adds 460 + 75 + 64.
                        arms = [r for r in rows if r.startswith("arm=")]
                        require(arms == ["arm=0 weight=904", "arm=1 weight=1503"],
                                f"arm order or weight differs: {arms}")
                    if backend == "aarch64":
                        # Both arms inherit the same unsaved LR from their parent.
                        require([link for kind, _, link in frames if kind == "C"] == [0, 0],
                                "one arm inherited the sibling's LR state")
                    if native:
                        other = run(exe, str(index), "42")[-1]
                        require(other == f"value=44 work={13 if historical else 24}", other)
                        print("  branch input 42:", other)
                if native:
                    require(rows[-1] == f"value=42 work={cost}", str(rows))
                    print(f"  native fixture {index}: {rows.pop()}")
                prefix, value = rows.pop().split("=")
                require(prefix == "max_explicit_slot", prefix)
                if index == 4:
                    require(int(value) > (6 if backend == "x86_64" else 15), "wide arguments unseen")
                    print(f"  ten-term sum: max emitted explicit FP slot {value}")
                traces[backend].append(rows)
                print(f"  emission {index}: {', '.join(rows)}")
            if not historical:
                for mode, expected_work in (("below", 4), ("edge", 311)):
                    rows = run(exe, "0", mode)
                    # Both emitters report one unit for f, plus 307 at the edge.
                    require(f"tail_pay={expected_work - 3}" in rows, str(rows))
                    if native:
                        require(rows[-1] == f"value=42 work={expected_work}", str(rows))
                    print(f"  synthetic entry {mode}: tail debit {expected_work - 3}" +
                          (f", native work {expected_work}" if native else " (emission)"))
            counts = {kind: sum(f[0] == kind for f in observed) for kind in "CTR"}
            print(f"{backend}: {len(observed)} linked transfers {counts}")

            if backend == "aarch64":
                require({(kind, link) for kind, _, link in observed} ==
                        {(kind, link) for kind in "CTR" for link in (0, 1)},
                        "missing an incoming LR state")
    x86, arm = traces["x86_64"], traces["aarch64"]
    require(x86 == arm, "compiler-event records differ")
    require(any(row.startswith("tail_pay=") for row in x86[0]), "missing tail")
    call = next(i for i, row in enumerate(x86[1]) if row.startswith("call_up="))
    require(call > 0 and x86[1][call - 1].startswith("pay="), "missing pre-call debit")
    foreign = next(name for name in EXPECTED if name != host)
    print(f"{foreign}: emitted bytes and compiler events only. Native host: {host}.")


if __name__ == "__main__":
    main()
