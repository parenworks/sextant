"""Optional offline test against the Jory FETCH branch and C3PO IMAP contract 4."""
from pathlib import Path
import subprocess

from debug import process, start, variables


APP = Path(__file__).resolve().parents[1] / "examples" / "jory-offline.lisp"
FUNCTIONS = ["dispatch-command", "handle-fetch", "fetch-response", "prepare-fetch",
             "parse-mime", "body-structure", "prepare-literal", "section-range", "send-literal"]


def inspect_fetch(dap):
    event = dap.event("stopped")
    assert event["reason"] == "exception" and "VECTOR" in event["description"], event
    trace = dap.dap("sextant/inspectionTrace", threadId=event["threadId"])
    frames = trace["frames"]
    top = frames[0]
    assert top["name"] == "CONSUME-SECTION" and Path(top["source"]["path"]) == APP
    assert any("SESSION-RECEIVED" in f["name"] for f in frames)
    fetch = next(f for f in frames if f["name"] == "FETCH-RESPONSE")
    assert Path(fetch["source"]["path"]).name == "fetch.lisp"
    session = next(b for b in fetch["bindings"] if b["name"] == "SESSION")
    assert any(m["role"] == "binding" and m["evidence"] == "sameObject" for m in session["matches"])
    fields = variables(dap, session["variablesReference"])
    assert fields["STATE"]["value"] == ":SELECTED"
    assert fields["WRITE-SEEN-P"]["value"] == "NIL"

    calls = trace["calls"]
    recorded = dap.dap("sextant/traceTree", threadId=trace["threadId"])["calls"]
    assert [c["callId"] for c in calls] == [c["callId"] for c in recorded]
    assert [c["function"] for c in calls[:5]] == ["JORY::" + name.upper() for name in FUNCTIONS[:5]]
    assert [c["depth"] for c in calls[:5]] == list(range(5))
    assert all(c["status"] == "active" for c in calls[:3])
    mime = calls[4]
    site = mime["definition"]
    assert Path(site["path"]).name == "mime.lisp"
    assert "(defun parse-mime" in Path(site["path"]).read_text().splitlines()[site["line"] - 1]
    assert mime["status"] == "return" and mime["returns"][0]["value"] == "#<PART>"
    assert 0 <= mime["durationUs"] <= calls[3]["durationUs"]
    assert all(v["index"] in (0, 2) for c in calls for v in c["arguments"])
    assert "LOGIN" not in str(calls)

    found, missing = [c for c in calls if c["function"] == "JORY::SECTION-RANGE"]
    assert found["arguments"][-1]["value"] == '"2"' and missing["arguments"][-1]["value"] == '"3"'
    assert missing["returns"][0]["value"] == "NIL"
    data = next(b for b in fetch["bindings"] if b["name"] == "BYTES")
    assert any(m.get("callId") == found["callId"] and m["role"] == "return" and
               m["evidence"] == "sameObject" for m in data["matches"])
    payload = next(b for b in top["bindings"] if b["name"] == "PAYLOAD")
    assert payload["matchesDatum"] and all(m["evidence"] == "possible" for m in payload["matches"])
    assert any(m.get("callId") == missing["callId"] and m["role"] == "return" for m in payload["matches"])
    print(f"PASS {len(calls)} Jory calls; MIME at {Path(site['path']).name}:{site['line']} "
          f"({mime['durationUs']} us); shared octets and possible NIL return")
    restart = next(r for r in trace["restarts"] if r["name"] == "ACCEPT-ABSENT")
    dap.dap("sextant/invokeRestart", frameId=top["id"], index=restart["index"])
    dap.event("continued")


def inspect_callback(dap):
    event = dap.event("stopped")
    assert event["reason"] == "exception" and "VECTOR" in event["description"]
    trace = dap.dap("sextant/inspectionTrace", threadId=event["threadId"])
    top = trace["frames"][0]
    assert top["name"] == "CONSUME-SECTION"
    assert not any("FETCH-RESPONSE" in f["name"] for f in trace["frames"])
    calls = trace["calls"]
    consumer, = [c for c in calls if c.get("handoff")]
    assert consumer["threadId"] == event["threadId"] and consumer["status"] == "active"
    parent = next(c for c in calls if c["callId"] == consumer["parentId"])
    assert parent["function"] == "JORY::SEND-LITERAL" and parent["status"] == "return"
    assert parent["threadId"] != consumer["threadId"] and calls[0]["status"] == "return"
    assert trace["requestId"] and all(c["requestId"] == trace["requestId"] for c in calls)
    assert any(c["function"] == "JORY::PARSE-MIME" for c in calls)
    assert all(not c["arguments"] and not c["returns"] for c in calls)
    restart = next(r for r in trace["restarts"] if r["name"] == "ACCEPT-ABSENT")
    dap.dap("evaluate", frameId=top["id"], context="repl", expression=f":restart {restart['index']}")
    dap.event("continued")
    print("PASS delayed consumer linked to completed Jory SEND-LITERAL on another thread, no snapshots")


def run(async_consumer):
    command = ["sbcl", "--noinform", "--non-interactive", "--load", str(APP),
               "--end-toplevel-options", "--debug"]
    functions = ["jory::" + fn for fn in FUNCTIONS]
    capture = {"arguments": [0, 2], "returns": [0]}
    if async_consumer:
        command.append("--async")
        functions.append("sextant-jory-demo::consume-section")
        capture = {"arguments": [], "returns": []}
    with subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as app:
        try:
            path = next(line.split()[1] for line in app.stdout if line.startswith("Socket: "))
            with process("--connect-runtime", path) as dap:
                start(dap, launch=False)
                dap.dap("sextant/setTrace", functions=functions, capture=capture)
                app.stdin.write("\n")
                app.stdin.flush()
                if async_consumer:
                    inspect_callback(dap)
                else:
                    inspect_fetch(dap)
            output = app.stdout.read()
            assert app.wait(timeout=5) == 0 and not Path(path).exists()
            assert "Accepted absent section 3" in output and "PASS synthetic FETCH" in output
            print("PASS ACCEPT-ABSENT recovered the consumer and closed the private runtime")
        finally:
            if app.poll() is None:
                app.kill()


if __name__ == "__main__":
    run(False)
    run(True)
