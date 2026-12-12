"""Local synthetic mirror, publisher and fresh client. Invoked by check.sh."""
import hashlib
import http.server
import os
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import urllib.error
import urllib.request

CREDIT = os.environ["CREDIT_FIXTURE"]
BEND = os.environ["BEND"]
CLIENT = os.environ["BEND_CREDIT_CLIENT"]


def tool(cwd, *args):
    return subprocess.check_output([CREDIT, *args], cwd=cwd, timeout=60)


def frame(block):
    return struct.pack("<Q", len(block)) + block


def contents_id(data):
    return hashlib.sha3_256(data).hexdigest()


def serve():
    db = Path.cwd()
    voucher = (db / "voucher").read_bytes()
    genesis = (db / "genesis").read_bytes()
    tool(db, "add", "genesis")
    history = bytearray(frame(genesis))

    class Mirror(http.server.BaseHTTPRequestHandler):
        def log_message(self, *args):
            pass

        def reply(self, status, data=b""):
            self.send_response(status)
            self.send_header("Content-Type", "application/octet-stream")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def do_GET(self):
            if self.path == "/objects/" + contents_id(voucher):
                self.reply(200, voucher)
            elif self.path == "/blocks":
                self.reply(200, history)
            elif self.path == "/header":
                self.reply(200, tool(db, "header"))
            elif self.path in ("/opening/claimant", "/opening/payout"):
                self.reply(200, tool(db, "opening", self.path.split("/")[-1]))
            else:
                self.reply(404)

        def do_POST(self):
            if self.path not in ("/redeem", "/block"):
                return self.reply(404)
            length = int(self.headers.get("Content-Length", "-1"))
            if not 0 < length <= 16504:
                return self.reply(400)
            raw = self.rfile.read(length)
            if len(raw) != length:
                return self.reply(400)
            (db / "incoming").write_bytes(raw)
            if self.path == "/redeem":
                result = subprocess.run([CREDIT, "mine", "1", "incoming"], cwd=db,
                                        capture_output=True, timeout=60)
                if result.returncode == 3:
                    return self.reply(409, result.stderr)
                result.check_returncode()
                raw = result.stdout
            else:
                tool(db, "add", "incoming")
            history.extend(frame(raw))
            self.reply(200)

    with http.server.HTTPServer(("127.0.0.1", 0), Mirror) as server:
        print(server.server_port, flush=True)
        server.serve_forever()


def fetch(base, path, payload=None):
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    with opener.open(base + path, data=payload, timeout=60) as response:
        return response.read()


def client_phase(base, genesis_pin, voucher_pin, phase):
    client = Path.cwd()

    def verdict(tip, who, amount, header, proof, expected_status=0, key=None):
        (client / "header").write_bytes(header)
        (client / "opening").write_bytes(proof)
        p = subprocess.run([CREDIT, "verify", tip, who, amount, key or who], cwd=client, timeout=60)
        assert p.returncode == expected_status, (tip, who, amount, p.returncode)

    def inspect(who, amount, key=None):
        blocks = fetch(base, "/blocks")
        addr = tool(client, "address", who)
        with tempfile.TemporaryDirectory(dir=client) as directory:
            replay = Path(directory)
            (replay / "blocks").write_bytes(blocks)
            (replay / "address").write_bytes(addr)
            out = subprocess.check_output([BEND, CLIENT], cwd=replay, text=True, timeout=120)
        selected_genesis, tip, entry = out.splitlines()
        assert selected_genesis == genesis_pin
        expected_entry = "absent"
        if amount != "absent":
            signing_key = tool(client, "address", key or who)
            expected_entry = f"{amount} {signing_key.hex()}"
        assert entry == expected_entry, (entry, expected_entry)
        header = fetch(base, "/header")
        proof = fetch(base, "/opening/" + who)
        verdict(tip, who, amount, header, proof, key=key)
        print(f"{who} {amount} tip={tip} C witness and Bend replay agree", flush=True)
        return tip, header, proof

    if phase == "redeem":
        assert not any(client.iterdir())
        raw = fetch(base, "/objects/" + voucher_pin)
        assert contents_id(raw) == voucher_pin
        fetch(base, "/redeem", raw)
        old_tip, old_head, old_credit = inspect("claimant", "10000")
        try:
            fetch(base, "/redeem", raw)
        except urllib.error.HTTPError as error:
            assert error.code == 409, error.code
        else:
            raise AssertionError("already consumed voucher accepted")
        # The beneficiary spends the 10,000-unit credit, paying the pool fee of 4,096.
        fetch(base, "/redeem", tool(client, "spend"))
        spent_tip, _, old_payout = inspect("payout", "5904")
        zero_tip, _, _ = inspect("claimant", "0", key="claimant/1")
        assert spent_tip == zero_tip

        (client / "paid-tip").write_text(old_tip)
        (client / "paid-header").write_bytes(old_head)
        (client / "paid-proof").write_bytes(old_credit)
        (client / "spent-proof").write_bytes(old_payout)
    else:
        old_tip = (client / "paid-tip").read_text()
        old_head = (client / "paid-header").read_bytes()
        old_credit = (client / "paid-proof").read_bytes()
        old_payout = (client / "spent-proof").read_bytes()
        tip, header, _ = inspect("claimant", "absent")
        payout_tip, payout_header, _ = inspect("payout", "absent")
        assert tip != old_tip and payout_tip == tip
        verdict(old_tip, "claimant", "10000", old_head, old_credit)
        verdict(tip, "claimant", "10000", header, old_credit, 2)
        verdict(tip, "payout", "5904", payout_header, old_payout, 2)
        verdict(tip, "claimant", "10000", old_head, old_credit, 2)
        verdict(old_tip, "claimant", "10001", old_head, old_credit, 2)
        print("duplicate rejected; historical credit still verifies at A1; stale credit and payout rejected at B3", flush=True)


def exercise(root):
    replica, rival, client = [root / role for role in ("replica", "rival", "client")]
    for place in (replica, rival, client):
        place.mkdir()

    # Replicate public inputs, retain only their pinned IDs for the client.
    with tempfile.TemporaryDirectory(dir=root) as original:
        genesis = tool(original, "mine", "0")
        voucher = tool(original, "voucher")
        (replica / "genesis").write_bytes(genesis)
        (replica / "voucher").write_bytes(voucher)
        (rival / "genesis").write_bytes(genesis)
        genesis_pin, voucher_pin = contents_id(genesis), contents_id(voucher)
    del genesis, voucher
    assert not Path(original).exists()
    print("original offline; fresh client; replicated public voucher", voucher_pin, flush=True)

    server = subprocess.Popen([sys.executable, __file__, "serve"], cwd=replica,
                              stdout=subprocess.PIPE, text=True)
    try:
        port = int(server.stdout.readline())
        base = f"http://127.0.0.1:{port}"
        args = [sys.executable, __file__, "client", base, genesis_pin, voucher_pin]
        subprocess.run([*args, "redeem"], cwd=client, check=True, timeout=480)
        # Independent miner builds three empty blocks on the common genesis.
        # The replica sees the two equal-work branches before the third wins.
        tool(rival, "add", "genesis")
        paid_branch = fetch(base, "/header")
        for nonce in ("2", "3"):
            fetch(base, "/block", tool(rival, "mine", nonce))
            assert fetch(base, "/header") == paid_branch
        fetch(base, "/block", tool(rival, "mine", "4"))
        winner = fetch(base, "/header")
        assert winner != paid_branch and winner == tool(rival, "header")
        subprocess.run([*args, "check-fork"], cwd=client, check=True, timeout=360)
    finally:
        server.terminate()
        server.wait(timeout=10)
        server.stdout.close()


if __name__ == "__main__":
    if not __debug__:
        raise SystemExit("this fixture requires Python assertions")
    if sys.argv[1:] == ["serve"]:
        serve()
    elif sys.argv[1:2] == ["client"]:
        client_phase(*sys.argv[2:])
    else:
        with tempfile.TemporaryDirectory() as workspace:
            exercise(Path(workspace))
