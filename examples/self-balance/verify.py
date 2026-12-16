"""Verify a candidate against the exact upstream commit underlying the checkout."""
import argparse
import hashlib
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
from io import BytesIO
from pathlib import Path

lab = Path(__file__).resolve().parent
repo = lab.parents[1]
rel = lab.relative_to(repo)
parser = argparse.ArgumentParser(description="Verify SelfBalance against a Kindelia upstream commit.")
parser.add_argument("output", nargs="?", type=Path, help="new directory for traces and fixtures (default: temporary)")
parser.add_argument("--upstream-ref", default="0eaa065270532ff281eef3c4c574de7163bcce7e",
                    help="local Git commit or ref for the unmodified baseline (default: %(default)s)")
args = parser.parse_args()
bend = Path(shutil.which(os.environ.get("BEND", "bend")) or "").resolve()
if not bend.is_file():
    sys.exit("Set BEND to the Bend 2.0.40 executable")
ref = subprocess.run(["git", "rev-parse", "--verify", "--end-of-options", f"{args.upstream_ref}^{{commit}}"],
                     cwd=repo, text=True, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
if ref.returncode:
    parser.error(f"upstream ref not found: {args.upstream_ref!r} (fetch it before running)")
sha = ref.stdout.strip()

def run(args,cwd,**kwargs):
    return subprocess.run([str(a) for a in args],cwd=cwd,check=True,**kwargs)

def build(src, dest, candidate):
    flags=["-DCHECK_BALANCE"] if candidate else []
    run(["cc","-std=gnu11","-O2","-pthread",*flags,"-I",src/"clang",
         lab/"fixture.c","-lm","-o",dest],src)

def c_run(out,exe,mode,last):
    out.mkdir()
    shutil.copy(exe,out/"fixture")
    run([sys.executable,lab/"cases.py",out,mode],out)
    with (out/"c.trace").open("w") as f:
        run([out/"fixture",last],out,stdout=f)
    return [s.split(maxsplit=8) for s in (out/"c.trace").read_text().splitlines()]

def replay(out,src):
    trace=run([bend,src/rel/"Replay.bend"],out,stdout=subprocess.PIPE).stdout
    assert trace==(out/"c.trace").read_bytes(), (out,src)
    (out/"bend.trace").write_bytes(trace)

def check(out):
    print("upstream",sha,flush=True)
    archive=subprocess.check_output(["git","archive",sha,"bend","clang"],cwd=repo)
    ref=out/"official"; ref.mkdir()
    with tarfile.open(fileobj=BytesIO(archive)) as tar:
        tar.extractall(ref,filter="data")
    (ref/rel).mkdir(parents=True)
    shutil.copy(lab/"Replay.bend",ref/rel)
    build(ref,out/"old-c",False)
    build(repo,out/"new-c",True)
    run([out/"new-c","u64"],out)
    for family,last in [("main",23),("legacy",15),("near",8),("mixed",8),("example",4),("price",6),("hash-price",6)]:
        dest=out/family
        rows=c_run(dest,out/"new-c",family,last)
        replay(dest,repo)
        why=[r[8] for r in rows]
        if family=="main":
            run([sys.executable,lab/"assert_trace.py",dest/"c.trace"],out)
        elif family=="near":
            for h in range(1,last+1):
                assert why[h]==("ok" if h%2 else "Inst: not a main and the init of its state")
        elif family=="legacy":
            assert all(why[h]=="ok" for h in [0,1,2,3,4,5,6,7,8,12,13,14])
            assert why[9]=="Inst: the Book has no such entry" and why[10].startswith("body:")
            assert why[11]=="Send: not enough coin" and why[15]=="ok has no arm for -"
        elif family=="example":
            assert all(w=="ok" for w in why) and rows[4][3]=="40/40"
        elif family=="mixed":
            assert all(w=="ok" for w in why)
            for h,data in [(7,(42).to_bytes(8,"little")),(8,b"")]:
                word=int.from_bytes(hashlib.sha3_256(data).digest()[:8],"little")
                assert rows[h][3:5]==[f"35/{word}","42/42"]
        else:
            assert all(w=="ok" for w in why)
            # Each one-transaction block adds twice the genesis path allowance.
            path_work = 2 * int(rows[0][1])
            work = [int(rows[h][1]) - int(rows[h-1][1]) - path_work for h in (3,4,5,6)]
            expected = ([420006, 422613, 586854, 3089574] if family == "price"
                        else [420006, 422622, 587430, 3098790])
            assert work == expected
            print(family,"work for 0/1/64/1024 iterations",*work,flush=True)
        if family in ["main","legacy","near"]:
            old=out/(family+"-official")
            oldrows=c_run(old,out/"old-c",family,last)
            for h in range(last+1):
                assert (dest/f"{h}.raw").read_bytes()==(old/f"{h}.raw").read_bytes()
            replay(old,ref)
            if family=="main":
                assert rows[:7]==oldrows[:7] and rows[7][8]=="ok"
                assert oldrows[7][8]=="Inst: not a main and the init of its state"
            else:
                assert (old/"c.trace").read_bytes()==(dest/"c.trace").read_bytes()
        print(family,last+1,"blocks verified",flush=True)
    # At 2,048 calls the charged work exceeds the minimum declared work.
    # Check the measured charge itself and the adjacent valid budget.
    for family, charge in [("price",5759142), ("hash-price",5777574)]:
        for cap in (charge, charge+1):
            traces=[]
            for exe, src in [(out/"new-c",repo), (out/"old-c",ref)]:
                if exe==out/"old-c" and family=="price":
                    continue
                dest=out/f"{family}-{cap}-{exe.name}"
                dest.mkdir()
                shutil.copy(exe,dest/"fixture")
                run([sys.executable,lab/"cases.py",dest,family,"boundary"],dest)
                (dest/"6.work").write_text(str(cap))
                with (dest/"c.trace").open("w") as f:
                    run([dest/"fixture","6"],dest,stdout=f)
                replay(dest,src)
                rows=[r.split(maxsplit=8) for r in (dest/"c.trace").read_text().splitlines()]
                assert all(r[8]=="ok" for r in rows)
                assert int(rows[-1][1])-int(rows[-2][1])-2*int(rows[0][1])==charge
                traces.append(dest)
            if len(traces)==2:
                for name in ["c.trace",*(f"{h}.raw" for h in range(7))]:
                    assert (traces[0]/name).read_bytes()==(traces[1]/name).read_bytes()
            print(family,"2048 calls, budget",cap,"charged",charge,flush=True)
    run([bend,repo/"bend/PROOF.bend","--check-only"],repo)
if args.output is not None:
    output=args.output.resolve()
    output.mkdir()
    check(output)
else:
    with tempfile.TemporaryDirectory() as tmp:
        check(Path(tmp))
