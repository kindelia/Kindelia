"""State, failure atomicity and work oracles independent of the second runtime."""
import hashlib
import sys
from pathlib import Path
lines=Path(sys.argv[1]).read_text().splitlines()
rows=[line.split(maxsplit=8) for line in lines]
assert [int(r[0]) for r in rows] == list(range(24))
def row(h, expected):
    assert tuple(rows[h][3:7])==expected, (h,rows[h],expected)
row(1,("37","0","0","0"))
row(3,("37/0","0","0","0"))
row(4,("40/3","0","0","0"))
row(7,("40/3","37/0","0","0"))
row(8,("40/3","40/40","0","0"))
row(9,("40/3","10000049/40","0","0"))
row(10,("40/3","10000049/10000049","0","0"))
row(12,("40/3","10000049/10000049","11/0","0"))
for h in range(13,18):
    row(h,("40/3","10000042/10000042","18/18","0"))
for h in [18,19,22,23]:
    row(h,("40/3","0/0","18/18","10000042"))
first_hash_word=int.from_bytes(hashlib.sha3_256(b"").digest()[:8],"little")
row(20,("40/3",f"0/{first_hash_word}","18/18","10000042"))
assert rows[21][3:7]==rows[20][3:7]
rejections={14:"Send: not enough coin",15:"Send: the contract is waiting",
            16:"body: its last definition is not a main",17:"body: line 3: a pair where the type is not a pair",
            23:"out of work"}
for h,r in enumerate(rows):
    assert r[8]==rejections.get(h,"ok"),(h,r)
    if h in rejections:
        # Payer loses its fee, rotates its key; contract state and sink revert.
        assert int(rows[h-1][2])-int(r[2])==9 and rows[h-1][7]!=r[7]
        assert rows[h-1][3:7]==r[3:7]
assert int(rows[22][1])-int(rows[21][1])-2*520*256==218228
assert int(rows[23][1])-int(rows[22][1])-2*520*256==218227
print("24 block states, 5 rejections, rollback, hash and exact work boundary verified")
