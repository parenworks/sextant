"""Exercise successive DAP sessions without restarting the application or its workers."""
from contextlib import contextmanager
import os
from pathlib import Path
import socket
import subprocess

from wire import Peer


@contextmanager
def connection(path):
    with socket.socket(socket.AF_UNIX) as sock:
        sock.settimeout(8)
        sock.connect(str(path))
        with sock.makefile("rb") as reader, sock.makefile("wb") as writer:
            dap = Peer(reader, writer)
            dap.dap("initialize", adapterID="sextant")
            dap.event("initialized")
            dap.dap("attach")
            dap.dap("configurationDone")
            assert not dap.dap("sextant/trace")["events"]
            yield dap, sock


@contextmanager
def application():
    with subprocess.Popen(["sbcl", "--noinform", "--non-interactive", "--load", "tests/lifecycle.lisp"],
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as app:
        def command(text):
            print(text, file=app.stdin, flush=True)
            result = app.stdout.readline().strip()
            assert result, text
            return result

        try:
            path = Path(app.stdout.readline().strip())
            assert path.is_socket(), path
            yield app.pid, path, command
        finally:
            if app.poll() is None:
                app.stdin.close()
                try:
                    app.wait(timeout=8)
                except subprocess.TimeoutExpired:
                    app.kill()
                    raise
        assert app.returncode == 0 and not path.parent.exists()


def batch(dap, command, seen, workers):
    last = int(command("submit"))
    stops = [dap.event("stopped") for _ in range(4)]
    assert sorted(s["reason"] for s in stops) == ["breakpoint"] * 2 + ["exception"] * 2
    threads = {s["threadId"] for s in stops}
    assert len(threads) == 4 and (not workers or threads == workers)
    workers.update(threads)
    handles = {}
    values = set()
    for thread in threads:
        view = dap.dap("sextant/inspectionTrace", threadId=thread)
        request = view["requestId"]
        assert request and request not in seen
        seen.add(request)
        submit, work = view["calls"]
        assert submit["requestId"] == work["requestId"] == request
        assert work["parentId"] == submit["callId"] and work["boundary"] == "test.queue"
        assert work["threadId"] == thread and work["status"] == "active"
        frame = view["frames"][0]["id"]
        scope = dap.dap("scopes", frameId=frame)["scopes"][0]["variablesReference"]
        local = next(v for v in dap.dap("variables", variablesReference=scope)["variables"]
                     if v["name"] == "PAYLOAD")
        ref = local["variablesReference"]
        values.add(int(dap.dap("variables", variablesReference=ref)["variables"][0]["value"]))
        assert dap.dap("scopes", frameId=frame)["scopes"][0]["variablesReference"] == scope
        handles[thread] = (frame, scope, ref)
    assert values == set(range(last - 3, last + 1))
    return handles


def expired(dap, handles):
    frame, scope, ref = handles
    dap.dap("scopes", frameId=frame, fails=True)
    for token in (scope, ref):
        dap.dap("variables", variablesReference=token, fails=True)


def resources(pid):
    proc = Path("/proc") / str(pid)
    if proc.is_dir():
        return tuple(len(list((proc / kind).iterdir())) for kind in ("fd", "task"))


def test_sessions():
    rounds = int(os.environ.get("SEXTANT_TEST_SESSIONS", "24"))
    assert rounds >= 2, "Exercise at least one disconnect and one EOF"
    with application() as (pid, path, command):
        seen, workers, old = set(), set(), None
        baseline = resources(pid)
        for turn in range(rounds):
            with connection(path) as (dap, _):
                dap.dap("sextant/setTrace", functions=["lifecycle-submit", "lifecycle-work"])
                handles = batch(dap, command, seen, workers)
                if old:
                    expired(dap, old)
                first, other, *_ = handles
                dap.dap("continue", threadId=first, frameId=handles[other][0], singleThread=True, fails=True)
                dap.dap("continue", frameId=handles[first][2], singleThread=True, fails=True)
                dap.dap("continue", threadId=first, singleThread=True)
                assert dap.event("continued")["threadId"] == first
                expired(dap, handles[first])
                old = handles[other]
                assert dap.dap("variables", variablesReference=old[2])["variables"]
                if turn % 3 == 0:
                    dap.dap("continue", threadId=other)
                    assert command("join") == "done"
                    expired(dap, old)
                    handles = batch(dap, command, seen, workers)
                    old = handles[other]
                if turn % 2 == 0:
                    dap.dap("disconnect")
                # Otherwise close the socket while the other workers are suspended.
            assert command("join") == "done"
            assert command("clean") == "clean"
            assert resources(pid) == baseline, (turn, baseline, resources(pid))
        print(f"PASS {rounds} sessions, {len(seen)} requests on {len(workers)} workers; fd/thread counts {baseline}")
        with connection(path) as (dap, _):
            dap.dap("sextant/setTrace", functions=["lifecycle-target", "lifecycle-echo"])
            assert command("retain") == "ready"
            events = dap.dap("sextant/trace")["events"]
            assert len(events) == 256 and events[-1]["seq"] == 2048
            assert command("gc") == "1"  # Only the active log, not payloads or request contexts.
            dap.dap("disconnect")
        assert command("clean") == "clean" and command("gc") == "0"
        with connection(path) as (dap, _):
            dap.dap("sextant/setTrace", functions=["lifecycle-target"])
            assert command("stale") == "expired"
            dap.dap("disconnect")
        print("PASS 256 events retained; full GC released 512 payloads, request contexts and detached log")
        assert command("clean") == "clean"
        with connection(path) as (dap, _):
            dap.dap("sextant/setTrace", functions=["lifecycle-submit", "lifecycle-work"])
            batch(dap, command, seen, workers)
            new_path = Path(command("restart"))
        assert not path.parent.exists() and new_path.is_socket()
        assert command("join") == "done"
        with connection(new_path) as (dap, _):
            dap.dap("disconnect")
        assert command("clean") == "clean"
    assert not new_path.parent.exists()
    print("PASS runtime stop releases workers and permits a new private endpoint")


def test_broken_writer():
    with application() as (pid, path, command):
        baseline = resources(pid)
        with connection(path) as (_, sock):
            # Fail the outgoing stopped event before the reader sees EOF.
            sock.shutdown(socket.SHUT_RD)
            command("submit")
            assert command("join") == "done"
            assert command("clean") == "clean"
        assert resources(pid) == baseline
        with connection(path) as (dap, sock):
            command("submit")
            for _ in range(4):
                dap.event("stopped")
            sock.shutdown(socket.SHUT_RD)
            dap.send(dict(type="request", seq=dap.sequence + 1, command="threads"))
            assert command("join") == "done"
            assert command("clean") == "clean"
        assert resources(pid) == baseline
        with connection(path) as (dap, _):
            dap.dap("disconnect")
    print("PASS debugger write failure does not replace the application's condition or strand workers")


def test_redefinition():
    source = Path(__file__).with_suffix(".lisp").resolve()
    line = next(i for i, text in enumerate(source.read_text().splitlines(), 1)
                if text.startswith("(defun lifecycle-target "))
    with application() as (_, path, command):
        with connection(path) as (dap, _):
            def break_on(*names):
                reply = dap.dap("setFunctionBreakpoints", breakpoints=[dict(name=n) for n in names])
                assert [b["verified"] for b in reply["breakpoints"]] == [True] * len(names)

            def call(expected):
                dap.dap("evaluate", context="repl", expression="(lifecycle-target 7)")
                tid = dap.event("stopped")["threadId"]
                assert dap.dap("stackTrace", threadId=tid, levels=1)["stackFrames"][0]["name"] == "LIFECYCLE-TARGET"
                dap.dap("continue", threadId=tid)
                dap.event("continued")
                assert dap.event("output")["output"].strip() == str(expected)

            dap.dap("sextant/setTrace", functions=["lifecycle-target"])
            break_on("lifecycle-target", "cl-user::lifecycle-target")
            break_on("lifecycle-target")
            call(8)
            reply = dap.dap("setBreakpoints", source=dict(path=str(source)),
                            breakpoints=[dict(line=line), dict(line=line + 1)])
            assert all(bp["verified"] for bp in reply["breakpoints"])
            dap.dap("evaluate", context="repl", expression="(defun lifecycle-target (x) (+ 100 x))")
            assert "LIFECYCLE-TARGET" in dap.event("output")["output"]
            call(107)
            break_on()
            dap.dap("setBreakpoints", source=dict(path=str(source)), breakpoints=[dict(line=line + 1)])
            call(107)
            a, b, c = dap.dap("sextant/traceTree")["calls"]
            assert a["definition"]["line"] == line and a["returns"][0]["value"] == "8"
            assert all("definition" not in row and row["returns"][0]["value"] == "107" for row in (b, c))
            dap.dap("disconnect")
        assert command("clean") == "clean"
        with connection(path) as (dap, _):
            dap.dap("evaluate", context="repl", expression="(lifecycle-target 7)")
            assert dap.event("output")["output"].strip() == "107"
            dap.dap("sextant/setTrace", functions=["lifecycle-late"])
            dap.dap("evaluate", context="repl", expression="(lifecycle-late)")
            assert command("wait") == "waiting"
            assert dap.dap("sextant/traceTree")["calls"][0]["status"] == "active"
            dap.dap("disconnect")
        with connection(path) as (dap, _):
            dap.dap("sextant/setTrace", functions=["lifecycle-target"])
            dap.dap("setFunctionBreakpoints", breakpoints=[dict(name="lifecycle-target")])
            assert command("release") == "finished"
            assert not dap.dap("sextant/trace")["events"]
            assert not dap.events
            dap.dap("disconnect")
    print("PASS redefinition, overlapping breakpoints, preserved replacement and late REPL worker isolation")


def test_handle_limit():
    with application() as (_, path, command):
        with connection(path) as (dap, _):
            dap.dap("evaluate", context="repl", expression="(lifecycle-large)")
            tid = dap.event("stopped")["threadId"]
            frame = dap.dap("stackTrace", threadId=tid, levels=1)["stackFrames"][0]["id"]
            scope = dap.dap("scopes", frameId=frame)["scopes"][0]["variablesReference"]
            ref = next(v["variablesReference"] for v in dap.dap("variables", variablesReference=scope)["variables"]
                       if v["name"] == "PAYLOAD")
            for start in range(0, 3840, 256):
                page = dap.dap("variables", variablesReference=ref, start=start, count=256)["variables"]
                assert len(page) == 256 and all(v["variablesReference"] for v in page)
            final = dap.dap("variables", variablesReference=ref, start=3840, count=256)["variables"]
            assert sum(bool(v["variablesReference"]) for v in final) == 254  # Scope and payload use two.
            overflow = dap.dap("variables", variablesReference=ref, start=4096, count=256)["variables"]
            assert len(overflow) == 256
            assert all(not v["variablesReference"] and "handle limit" in v["value"] for v in overflow)
            assert dap.dap("variables", variablesReference=ref, start=3584, count=256)["variables"] == page
            dap.dap("continue", threadId=tid)
            assert dap.event("output")["output"].strip() == "4352"
            expired(dap, (frame, scope, ref))
            dap.dap("disconnect")
        assert command("clean") == "clean"
    print("PASS bounded live handles; existing references and resume still work at capacity")


if __name__ == "__main__":
    test_sessions()
    test_broken_writer()
    test_redefinition()
    test_handle_limit()
