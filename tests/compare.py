"""Warm-cache smoke comparison. Arguments: Sextant binary, Alive-LSP checkout."""
import os
from pathlib import Path
import socket
import subprocess
import sys
import tempfile
import time

from wire import Peer


def probe(executable, alive, root):
    source = "(in-package :cl-user)\n(defun probe (xs) (mapcar #'identity xs))\n"
    file = root / "probe.lisp"
    file.write_text(source)
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    cmd = (["sbcl", "--noinform", "--non-interactive",
            "--eval", '(push (truename (uiop:getenv "ALIVE_DIR")) asdf:*central-registry*)',
            "--eval", "(ql:quickload :alive-lsp)",
            "--eval", f"(bt:join-thread (alive/server:start :port {port}))"]
           if alive else [executable, "--no-dap"])
    started = time.monotonic()
    process = subprocess.Popen(cmd, stdin=subprocess.PIPE, cwd=root,
                               stdout=subprocess.DEVNULL if alive else subprocess.PIPE,
                               env=dict(os.environ, ALIVE_DIR=str(alive) + "/",
                                        SEXTANT_LOG=str(root / "server.log")))
    try:
        peer = Peer.connect(port) if alive else Peer(process.stdout, process.stdin)
        caps = peer.lsp("initialize", dict(processId=os.getpid(), rootUri=root.as_uri(),
                                           capabilities={}))["capabilities"]
        print("Alive" if alive else "Sextant", "ready ms", round((time.monotonic()-started)*1000))
        print("advertised", sorted(k for k, v in caps.items() if v))
        peer.lsp("initialized", {}, True)
        doc = dict(uri=file.as_uri())
        peer.lsp("textDocument/didOpen", dict(textDocument=dict(
            **doc, text=source, languageId="lisp", version=1)), True)
        for op in ("completion", "hover", "definition", "documentSymbol", "semanticTokens/full"):
            params = dict(textDocument=doc)
            if op in ("completion", "hover", "definition"):
                params["position"] = dict(line=1, character=22)
            if op == "completion":
                params["context"] = dict(triggerKind=1)
            before = time.monotonic()
            result = peer.lsp("textDocument/" + op, params)
            print(op, round((time.monotonic()-before)*1000, 1), "ms",
                  "nonempty", bool(result), "mapcar", "mapcar" in str(result).lower(),
                  str(result)[:68])
        print(next(s for s in Path(f"/proc/{process.pid}/status").read_text().splitlines()
                   if s.startswith("VmRSS:")))
    finally:
        process.terminate()
        process.wait(timeout=5)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        for checkout in (None, Path(sys.argv[2]).resolve()):
            probe(str(Path(sys.argv[1]).resolve()), checkout, Path(directory))
