"""Generate small, typed NanoBend programs. All values are native base units."""
import sys
from pathlib import Path
import subprocess

out = Path(sys.argv[1])
owner, control, vault, child, sink = subprocess.check_output(
    [str(out / "fixture"), "addresses"], text=True
).splitlines()
common = """D = @1;
S = U64 | U64;
I = (S & D) | (@2 & S);
A = @0 & U64 & U64 & D;
init : D → S = λ-x. -0;
"""
main = "main : S & A → I = "
control_source = common + main + "λ! λ-s. λ! λ-f. λ! λc. λ-rest. -(-c,-$);\n"
def deploy(source):
    data = source.encode()
    padded = data + b"\0" * (-len(data) % 8)
    nums = [int.from_bytes(padded[i:i+8], "little") for i in range(0,len(padded),8)]
    return "-" + "".join(f"+(0x{n:x}," for n in nums) + "-$" + ")" * len(nums)
def send(addr, coin, arg="-$"):
    return f"++-({addr},{coin},{arg})"
def cmd(addr, coin, op):
    return send(addr,coin,f"+({op},-$)")
def dispatch(name, actions):
    # Dispatch a U64 with typed NanoBend arms. No default after the last arm.
    rows = []
    for i, action in enumerate(actions):
        otherwise = f"-: λ$ λ! λn. λx. {name}{i+1}(n,x); " if i+1 < len(actions) else ""
        rows.append(f"{name}{i} : U64 & X → I = λ! λ+n. λx. {name}arm{i}([n == {i}],n,x);")
        rows.append(f"{name}arm{i} : B & U64 & X → I = λ! λ{{{otherwise}+: λ$ λ! λ-n. λ{'' if 'x' in action else '-'}x. {action}}};")
    return "\n".join(rows) + "\n"

source = common.replace("I = ", "Ext = @2 | ⊤;\nI = ").replace("(@2 & S)", "(Ext & S)") + """B = ⊤ | ⊤;
X = D;
one : D → U64 = λ{+: λ! λn. λ{-: λ$ n}};
finish : U64 → I = λ+n. -(-n,+(n,-$));
read : ⊤ → I = λ$ +(+$,+0);
sweep : U64 → I = λn. +(-++-(SINK,n,-$),+3);
checked : B → I = λ{+: λ$ read($)};
""" .replace("SINK",sink)
source += dispatch("m",[
    "read($)", f"+(-{cmd(child,7,0)},+1)", f"+(-{cmd(child,7,0)},+2)",
    f"+(-{cmd(child,1,4)},+3)", f"+(-{cmd(vault,0,0)},+3)", "+(+$,+4)",
    "+(-+++ -$,+5)"
])
source += dispatch("r",[
    "finish(one(x))","checked([one(x) == 18])",f"+(-{send(sink,999999999999)},+3)",
    "finish(0)","sweep(one(x))","finish(first(x))"
])
source += """first : D → U64 = λ{+: λ! λn. λ-tail. n};
enter : D → I = λ{+: λ! λn. λtail. m0(n,tail)};
zero : B & U64 & D → I = λ! λ{+: λ$ λ! λs. λx. r0(s,x)};
""" + main + """λ! λ{
 -: λ-prev. λ! λ-from. λ! λ-coin. λ! λ-h. λarg. enter(arg);
 +: λs. λ! λ-from. λ! λcoin. λ! λ-h. λx. zero([coin == 0],s,x)
};
"""
(out/"vault.nb").write_text(source)
# Book entry numbers are one per top-level definition, including aliases.
def names(source):
    import re
    return re.findall(r"^(\w+)\s*[:=]", source, re.M)
def inst(start, src, salt):
    defs=names(src)
    return f"+-({start+defs.index('main')},{start+defs.index('init')},{salt},-$)"
base=3+len(names(control_source))
actions = [
  send(control,37), deploy(control_source), inst(3,control_source,1), send(control,3),
  deploy(source), send(vault,37), inst(base,source,2), cmd(vault,3,0),
  cmd(vault,0,0), cmd(vault,0,0), send(child,11), inst(base,source,3),
  cmd(vault,0,1),cmd(vault,0,2),cmd(vault,0,3),"!EXTBODY",
  "!ADDRESS",cmd(vault,0,5),cmd(vault,0,0),cmd(vault,0,6), "+++-$",cmd(vault,0,0),cmd(vault,0,0),
]
def hash_check(words, mismatch=False):
    import hashlib
    data = b"".join(n.to_bytes(8, "little") for n in words)
    digest = hashlib.sha3_256(data).digest()
    want = [int.from_bytes(digest[i:i+8], "little") for i in range(0,32,8)]
    want[3] ^= mismatch
    payload = "-$"
    for n in reversed(words):
        payload = f"+({n},{payload})"
    expr = f"[[[[[a ^ {want[0]}] | [b ^ {want[1]}]] | [c ^ {want[2]}]] | [d ^ {want[3]}]] == 0]"
    test = "ok("+expr+")"
    test = "λ{-: λ$ "+test+"}"
    for v in reversed("abcd"):
        test = "λ{+: λ! λ"+v+". "+test+"}"
    return f"""!S = ⊤ | ⊤;
I = (S & @1) | (@2 & S);
ok : S → I = λ{{+: λ$ -(-$,-$)}};
check : @1 → I = {test};
main : S & @0 & U64 & U64 & @1 → I = λ! λ{{
-: λ$ λ-rest. +(+++{payload},+$);
+: λ$ λ! λ-f. λ! λ-c. λ! λ-h. λarg. check(arg)
}};
"""
def body_for(ty, literal):
    return f"""!S = ⊤ | ⊤;
E = {ty};
main : S & @0 & U64 & U64 & @1 → (S & @1) | (E & S) = λ! λ-s. λ-rest. +({literal},-$);
"""
actions[15] = body_for("@2 | ⊤", "+$")
actions[16] = body_for("@2 | ⊤", "+" + child)
# Matching unextended diagnostics and exact Bytes are tested separately.
if len(sys.argv)>2 and sys.argv[2]=="legacy":
    actions = actions[:4] + ["+++-$", "++++(0,-$)", "++++(7,+(8,-$))",
                              send(control,0), "+-(18446744073709551615,0,0,-$)",
                              "++++"+child, send(control,999999999999),
                              hash_check([]),hash_check([0]),hash_check([7,8]),hash_check([7,8],True)]
elif len(sys.argv)>2 and sys.argv[2]=="near":
    actions = []
    at = 3
    for i, wrapper in enumerate(["@2 | U64", "⊤ | @2", "@2 | (@2 | ⊤)", "Look | ⊤"]):
        fake = "Look = @1 | (U64 & U64 & U64 & @1) | (@0 & U64 & @1) | @1;\n" if "Look" in wrapper else ""
        program = fake + common.replace("I = ",f"Ext = {wrapper};\nI = ").replace("(@2 & S)","(Ext & S)") + main + "λ! λ-s. λ-rest. -(-0,-$);\n"
        actions += [deploy(program),inst(at,program,100+i)]
        at += len(names(program))
elif len(sys.argv)>2 and sys.argv[2]=="example":
    example=(Path(__file__).parent/"read.nb").read_text()
    actions=[send(control,37),deploy(example),inst(3,example,1),send(control,3)]
elif len(sys.argv)>2 and sys.argv[2]=="mixed":
    # A legacy caller resumes with Hash([child reply]); an opt-in caller
    # resumes with SelfBalance after the legacy callee finishes Hash([]).
    def mixed(extended, target):
        prefix = "-" if extended else ""
        common_type=common.replace("I = ", "Ext = @2 | ⊤;\nI = ").replace("(@2 & S)", "(Ext & S)") if extended else common
        read = "+$" if extended else "+++-$"
        on_return = "+(+$,+0)" if extended else "+(+++arg,+0)"
        return common_type + f"""B = ⊤ | ⊤;
finish : D → I = λ{{+: λ! λ+n. λ-rest. -(-n,+(n,-$))}};
start : D → I = λ{{
-: λ$ +({read},+0);
+: λ-any. +({prefix}{send(target,0 if extended else 2)},+1)
}};
resume : B & D → I = λ! λ{{
-: λ$ λ{'-arg' if extended else 'arg'}. {on_return};
+: λ$ λarg. finish(arg)
}};
""" + main + """λ! λ{
-: λ-prev. λ! λ-f. λ! λ-c. λ! λ-h. λarg. start(arg);
+: λn. λ! λ-f. λ! λ-c. λ! λ-h. λarg. resume([n == 0],arg)
};
"""
    old = mixed(False,vault)
    new = mixed(True,control)
    actions=[deploy(old),deploy(new),inst(3,old,1),inst(3+len(names(old)),new,2),
             send(control,37),send(vault,40),cmd(control,0,1),cmd(vault,0,1)]
elif len(sys.argv)>2 and sys.argv[2] in ("price","hash-price"):
    # Same padded source length, state, CLI entry point and loop for both actions.
    ext = sys.argv[2]=="price"
    head = common.replace("I = ", "Ext = @2 | ⊤;\nI = ").replace("(@2 & S)", "(Ext & S)") if ext else common
    read = "+$" if ext else "+++-$"
    loop = head + f"""B = ⊤ | ⊤;
again : B & U64 → I = λ! λ{{-: λ$ λn. +({read},+[n - 1]); +: λ$ λ-n. -(-0,-$)}};
step : U64 → I = λ+n. again([n == 0],n);
begin : D → I = λ{{+: λ! λn. λ-rest. step(n)}};
""" + main + """λ! λ{
-: λ-prev. λ! λ-f. λ! λ-c. λ! λ-h. λarg. begin(arg);
+: λn. λ-rest. step(n)
};
"""
    loop = loop.encode().ljust(768).decode()
    actions = [deploy(loop), inst(3,loop,2)] + [cmd(vault,0,n) for n in (0,1,64,1024)]
else:
    # Exact budget observed for the read in this fixture, with an identical pre-call state.
    (out/"22.work").write_text("218228")
    (out/"23.work").write_text("218227")
if sys.argv[2:] in (["price","stress"],["hash-price","stress"]):
    actions[-1] = cmd(vault,0,250000)
    (out/"6.work").write_text(str(1<<28))
for i,a in enumerate(actions,1):
    (out/f"{i}.act").write_text(a)
