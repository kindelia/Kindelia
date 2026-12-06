"""Check two NanoBend emitter backends on small, successful programs (Linux x86-64 or AArch64)."""
from pathlib import Path
import hashlib
import platform
import subprocess
import sys
import tempfile

BLOB = "7ca507b61a344850b76a74d27c67b937e8eb5f4d"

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

int main(int argc, char **argv) {
  if (argc != 2) return 2;
  const char *programs[] = {
    "inc : U64 → U64 = λx. [x + 1]; f : U64 → U64 = λx. inc(x);",
    "id : U64 → U64 = λx. x; f : U64 → U64 = λx. [id(x) + 1];",
    "addPair : U64 & U64 → U64 = λ! λx. λy. [x + y]; "
    "f : U64 → U64 = λx. addPair(x,1);",
    "id : U64 → U64 = λx. x; f : U64 → U64 = λx. [id(x) + id(1)];",
    "sum : U64 & U64 & U64 & U64 & U64 & U64 & U64 & U64 & U64 & U64 → U64 = "
    "λ! λa. λ! λb. λ! λc. λ! λd. λ! λe. λ! λf. λ! λg. λ! λh. λ! λi. λj. "
    "[a + [b + [c + [d + [e + [f + [g + [h + [i + j]]]]]]]]]; "
    "total : U64 → U64 = λx. sum(x,1,0,0,0,0,0,0,0,0);"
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
  FUEL = LEFT = 64;
  // Invoke the host C loader directly. Its normal stack-switch thunk would
  // execute target instructions. These files have no Book references.
  TYPES_LEN = 1;
  Load load = {programs[i], &entry, &last, 0};
  TRAPPED = 1;
  load_work(&load);
  TRAPPED = 0;
  load_shut();
  if (!load.ok || !entry) {
    fprintf(stderr, "%s\n", WHY);
    return 1;
  }
  printf("max_explicit_slot=%u\n", review_peak);
#if REVIEW_NATIVE
  Val result;
  if (!fun_call(entry, 41, &result)) return 1;
  printf("value=%llu work=%llu\n", result, 64 - FUEL);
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
  if (op == OP_PAY) {
    // Only successful fallthrough reaches the next emitted instruction.
    NOW.review_paid += a;
    printf("pay=%u\n", a);
  }
  if (op == OP_CAL) {
    if ((u64)c > 3 * NOW.review_paid) {
      fprintf(stderr, "review: retained slots exceed the candidate credit\n");
      exit(1);
    }
    printf("call_up=%u/paid=%llu\n", c, NOW.review_paid);
  }
  if (op == OP_TCL) printf("tail_pay=%u\n", c);
  if (op == OP_RET) printf("ret_pay=%u\n", b);
'''


def instrument(source, selectors, hook, backend):
    arm, x86 = selectors
    source = (source.replace(arm, f"#if {int(backend == 'aarch64')}")
                    .replace(x86, f"#elif {int(backend == 'x86_64')}")
                    .replace(hook, TRACE + hook))
    field = "  u32 held[16];"
    require(source.count(field) == 1, "path snapshot changed")
    source = source.replace(field, "  u64 review_paid;\n" + field)
    source = "static unsigned review_peak;\n" + source
    for function, reg in (("asm_load", "d"), ("asm_save", "s")):
        signature = f"static void {function}(u32 {reg}, u32 b, u32 i) {{"
        require(source.count(signature) == 2, "unexpected backend memory helpers")
        guard = r'if (b == FP && (u64)i >= GUARD) { fputs("unbounded flow slot\n", stderr); exit(1); }'
        source = source.replace(signature, signature + "\n  " + guard + "\n  if (b == FP && i > review_peak) review_peak = i;")
    return source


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
    require(ident == BLOB, f"unexpected source blob {ident}")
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
            variant = instrument(source, selectors, hook, backend)
            (wd / "emitter.c").write_text(variant)
            subprocess.run(["cc", "-std=gnu11", "-O2", f"-DREVIEW_NATIVE={native}",
                            str(driver), "-o", str(exe)], check=True)
            actual = run(exe, "bytes")
            require(actual == [f"{name}={value}" for name, value in
                               zip(("call", "tail", "ret"), expected)], str(actual))
            print(f"{backend} frame bytes OK (up=3)")
            traces[backend] = []
            for index, cost in enumerate((4, 5, 7, 7, 47)):
                rows = run(exe, str(index))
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
    x86, arm = traces["x86_64"], traces["aarch64"]
    require(x86 == arm, "compiler-event records differ")
    require(any(row.startswith("tail_pay=") for row in x86[0]), "missing tail")
    call = next(i for i, row in enumerate(x86[1]) if row.startswith("call_up="))
    require(call > 0 and x86[1][call - 1].startswith("pay="), "missing pre-call debit")
    foreign = next(name for name in EXPECTED if name != host)
    print(f"{foreign}: emitted bytes and compiler events only. Native host: {host}.")


if __name__ == "__main__":
    main()
