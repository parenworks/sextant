"""Exercise one real SBCL image through two independent protocol connections."""
from contextlib import contextmanager
import os
from pathlib import Path
import subprocess
import sys
import tempfile

from wire import Peer


SERVER = Path(sys.argv[1]).resolve()
FIXTURE = Path(__file__).with_name("debug-fixture.lisp").resolve()
TEXT = FIXTURE.read_text()
DOC = dict(uri=FIXTURE.as_uri())
VIEW = dict(start=dict(line=0, character=0), end=dict(line=100, character=0))


@contextmanager
def process(*args):
    with tempfile.TemporaryDirectory() as directory:
        child = subprocess.Popen([SERVER, *args], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                 env=dict(os.environ, SEXTANT_LOG=str(Path(directory)/"log")))
        try:
            yield Peer(child.stdout, child.stdin)
            assert child.wait(timeout=6) == 0
        finally:
            if child.poll() is None:
                child.kill()
                child.wait()


def start(dap, launch=True, program=FIXTURE):
    caps = dap.dap("initialize", adapterID="sextant", supportsVariablePaging=True)
    assert caps["supportsConfigurationDoneRequest"] and caps["supportsExceptionInfoRequest"]
    dap.event("initialized")
    if launch:
        dap.dap("launch", program=str(program))
    else:
        dap.dap("attach")
    assert dap.dap("setFunctionBreakpoints", breakpoints=[])["breakpoints"] == []
    assert dap.dap("setBreakpoints", source=dict(path=str(FIXTURE)), breakpoints=[])["breakpoints"] == []
    dap.dap("setExceptionBreakpoints", filters=["errors"])
    dap.dap("configurationDone")


def variables(dap, ref, **args):
    items = dap.dap("variables", variablesReference=ref, **args)["variables"]
    return {item["name"]: item for item in items}


def examine(dap):
    event = dap.event("stopped")
    assert event["reason"] == "exception" and not event["allThreadsStopped"], event
    tid = event["threadId"]
    assert tid in [t["id"] for t in dap.dap("threads")["threads"]]
    assert "NUMBER" in dap.dap("exceptionInfo", threadId=tid)["description"]
    frames = dap.dap("stackTrace", threadId=tid, levels=1)["stackFrames"]
    assert len(frames) == 1 and frames[0]["name"] == "FIXTURE-FAILURE", frames
    frame = frames[0]
    assert frame["source"]["path"] == str(FIXTURE), frame
    assert "(error " in TEXT.split("\n")[frame["line"]-1], frame
    fid = frame["id"]
    scopes = dap.dap("scopes", frameId=fid)["scopes"]
    values = variables(dap, scopes[0]["variablesReference"])
    assert values["ISSUES"]["value"] == "12" and values["WEIGHT"]["value"] == "NIL", values
    assert variables(dap, scopes[1]["variablesReference"])["Datum"]["value"] == "NIL"
    project = values["PROJECT"]["variablesReference"]
    trace = dap.dap("sextant/inspectionTrace", frameId=fid)
    assert trace["threadId"] == tid and trace["conditionReference"] == scopes[1]["variablesReference"]
    assert trace["events"] == [] and "NUMBER" in trace["condition"]
    assert any(r["name"] == "USE-WEIGHT" for r in trace["restarts"])
    top, method, caller = trace["frames"][:3]
    assert top["id"] == fid and "FIXTURE-SCORE" in method["name"] and caller["name"] == "FIXTURE-RUN"
    assert all("SB-IMPL" not in f["name"] for f in trace["frames"])
    assert len(trace["frames"]) <= 12 and trace["hiddenFrames"] > 0
    for entry in (top, method):
        bindings = {b["name"]: b for b in entry["bindings"]}
        assert bindings["PROJECT"]["variablesReference"] == project
        assert bindings["WEIGHT"]["matchesDatum"] and "matchesDatum" not in bindings["PROJECT"]
        for name in ("PROJECT", "WEIGHT"):
            pos = bindings[name]["bindingRange"]["start"]
            assert TEXT.splitlines()[pos["line"]][pos["character"]:].startswith(name.lower())
    assert dap.dap("evaluate", frameId=method["id"], expression="project",
                   context="hover")["variablesReference"] == project
    fields = variables(dap, project)
    assert fields["NAME"]["value"] == '"Project"', fields
    ref = fields["ITEMS"]["variablesReference"]
    page = variables(dap, ref, start=1, count=1)
    assert list(page) == ["[1]"]
    table = page["[1]"]["variablesReference"]
    assert variables(dap, table)[":SELF"]["variablesReference"] == table
    assert dap.dap("evaluate", context="hover", expression="project", frameId=fid)["variablesReference"] == project
    dap.dap("evaluate", context="hover", expression="(error \"never evaluate\")", frameId=fid, fails=True)
    assert dap.dap("evaluate", context="repl", expression="(+ issues 1)", frameId=fid)["result"] == "13"
    return tid, fid, project, variables(dap, ref)["[0]"]["value"]


def recover(dap, fid):
    restart = next(r for r in dap.dap("sextant/restarts", frameId=fid)["restarts"]
                   if r["name"] == "USE-WEIGHT")
    dap.dap("sextant/invokeRestart", frameId=fid, index=restart["index"], arguments=[3])
    dap.event("continued")
    dap.dap("scopes", frameId=fid, fails=True)
    dap.dap("sextant/inspectionTrace", frameId=fid, fails=True)


def test_forms():
    with process("--no-compile") as lsp:
        caps = lsp.lsp("initialize", dict(capabilities={}))["capabilities"]
        assert "inlineValueProvider" not in caps
        assert caps["experimental"]["sextant"]["version"] == 1
        lsp.lsp("initialized", {}, True)
        text = ("(in-package #:cl-user)\n; λ\n(defun get-demo (x) (when x 1))\n(get-demo t)\n"
                "(in-package :other-package)\n(defun get-demo () nil)\n(get-demo)")
        lsp.lsp("textDocument/didOpen", dict(textDocument=dict(**DOC, text=text, version=1,
                                                                languageId="lisp")), True)

        def at(method, line, col, **options):
            return lsp.lsp(method, dict(textDocument=DOC, position=dict(line=line, character=col), **options))

        for call, declaration in [(3, 2), (6, 5)]:
            location = at("textDocument/definition", call, 2)
            assert location["range"]["start"] == dict(line=declaration, character=7), location
        assert "get-demo" in str(at("textDocument/completion", 3, 2))
        assert "common-lisp-user" in str(at("textDocument/hover", 3, 2)).lower()
        assert any(r["range"]["start"]["line"] == 3 for r in at("textDocument/references", 3, 2))
        assert at("sextant/formBounds", 2, 23, topLevel=True)["range"]["start"]["character"] == 0
        expansion = at("sextant/macroexpand", 2, 23, once=True)
        assert expansion["expanded"] and expansion["text"].startswith("(IF X"), expansion
        assert expansion["package"] == "COMMON-LISP-USER"
        lsp.lsp("textDocument/didClose", dict(textDocument=DOC), True)
        assert at("textDocument/definition", 3, 2) is None
        lsp.lsp("shutdown")
        lsp.lsp("exit", notify=True)
    print("PASS LSP package context, source navigation, explicit macro expansion and UTF-8 framing")


def test_shared():
    with process("--dap-port", "0", "--no-compile") as lsp:
        caps = lsp.lsp("initialize", {"capabilities": {"textDocument": {"inlineValue": {}}}})
        assert caps["capabilities"]["inlineValueProvider"]
        lsp.lsp("initialized", {}, True)
        lsp.lsp("textDocument/didOpen", dict(textDocument=dict(**DOC, version=1, text=TEXT,
                                                                languageId="lisp")), True)
        dap = Peer.connect(lsp.lsp("sextant/debugEndpoint", {})["port"])
        start(dap)
        tid, fid, ref, index = examine(dap)
        assert index == "42"
        args = dict(textDocument=DOC, range=VIEW, context=dict(frameId=fid, stoppedLocation=VIEW))
        inline = lsp.lsp("textDocument/inlineValue", args)
        assert any(item["text"] == "WEIGHT = NIL (matches error datum)" for item in inline), inline
        for item in inline:
            pos = item["range"]["start"]
            assert TEXT.split("\n")[pos["line"]][pos["character"]:].startswith(item["text"].split()[0].lower())
        assert inline == dap.dap("sextant/inlineValues", path=str(FIXTURE), text=TEXT, frameId=fid)["values"]
        lsp.lsp("textDocument/didChange", dict(textDocument=dict(**DOC, version=2),
                                               contentChanges=[dict(text="; edit\n"+TEXT)]), True)
        assert lsp.lsp("textDocument/inlineValue", args) == []
        dap.dap("evaluate", context="repl", expression="(fixture-run 73)")
        second, other, handle, other_index = examine(dap)
        assert second != tid and other != fid and other_index == "73"
        dap.dap("sextant/inspectionTrace", frameId=fid, threadId=second, fails=True)
        dap.dap("sextant/inspectionTrace", frameId=ref, fails=True)
        recover(dap, fid)
        dap.event("terminated")
        assert "Recovered: 36" in dap.event("output")["output"]
        dap.dap("variables", variablesReference=ref, fails=True)
        assert "NAME" in variables(dap, handle)
        assert dap.dap("sextant/inspectionTrace", threadId=second)["frames"][0]["id"] == other
        restarts = dap.dap("evaluate", frameId=other, context="repl", expression=":restarts")["result"]
        number = next(line.split(":", 1)[0] for line in restarts.splitlines() if ": USE-WEIGHT " in line)
        for invalid in ("(+ 1 2)", "[3] [4]", "[3,]"):
            dap.dap("evaluate", frameId=other, context="repl",
                    expression=f":restart {number} {invalid}", fails=True)
        assert "NAME" in variables(dap, handle)
        dap.dap("evaluate", frameId=other, context="repl", expression=f":restart {number} [4]")
        dap.event("continued")
        assert "Recovered: 48" in dap.event("output")["output"]
        dap.dap("variables", variablesReference=handle, fails=True)
        dap.dap("disconnect")
        lsp.lsp("shutdown")
        lsp.lsp("exit", notify=True)
    print("PASS LSP + DAP: two suspended threads, condition, objects, inline values and owner restart")


def test_breakpoints():
    with process("--dap") as dap:
        start(dap, launch=False)
        dap.dap("evaluate", context="repl", expression="(defun peer-break (x) (+ x 1))")
        assert "PEER-BREAK" in dap.event("output")["output"]
        bp = dap.dap("setFunctionBreakpoints", breakpoints=[dict(name="peer-break"),
                                                           dict(name="no-such-fixture")])
        assert [b["verified"] for b in bp["breakpoints"]] == [True, False], bp
        dap.dap("evaluate", context="repl", expression="(peer-break 42)")
        event = dap.event("stopped")
        assert event["reason"] == "breakpoint"
        tid = event["threadId"]
        frame = dap.dap("stackTrace", threadId=tid, levels=1)["stackFrames"][0]
        assert frame["name"] == "PEER-BREAK", frame
        scope = dap.dap("scopes", frameId=frame["id"])["scopes"][0]
        assert variables(dap, scope["variablesReference"])["ARG0"]["value"] == "42"
        dap.dap("setFunctionBreakpoints", breakpoints=[])
        dap.dap("continue", threadId=tid)
        assert dap.event("output")["output"].strip() == "43"
        dap.dap("disconnect")
    print("PASS verified and missing function breakpoints, entry arguments and original return value")


def test_condition_inspection():
    with process("--dap") as dap:
        start(dap, launch=False)
        for form in ["(defclass triage-issue () ((urgency)))",
                     "(defmethod grade-issue ((issue triage-issue)) "
                     "(declare (optimize (debug 3) (speed 0))) (slot-value issue 'urgency))"]:
            dap.dap("evaluate", context="repl", expression=form)
            dap.event("output")

        for form, field, value in [("(grade-issue (make-instance 'triage-issue))", "Slot", "URGENCY"),
                                   ("(/ 3 0)", "Operation", "/"),
                                   ("(symbol-value 'missing-test-var)", "Variable", "MISSING-TEST-VAR"),
                                   ("(symbol-function 'missing-test-fn)", "Function", "MISSING-TEST-FN")]:
            dap.dap("evaluate", context="repl", expression=form)
            tid = dap.event("stopped")["threadId"]
            result = dap.dap("sextant/inspectionTrace", threadId=tid)
            top = result["frames"][0]
            assert top["name"] not in ("CAPTURE-FRAMES", "DAP-STOP")
            ref = result["conditionReference"]
            fields = variables(dap, ref)
            assert fields[field]["value"] == value, fields
            if field == "Slot":
                assert "GRADE-ISSUE" in top["name"]
                issue = next(v for v in top["bindings"] if v["name"] == "ISSUE")
                assert issue["variablesReference"] == fields["Instance"]["variablesReference"] > 0
            if field == "Operation":
                operands = variables(dap, fields["Operands"]["variablesReference"])
                assert operands["CAR"]["value"] == "3"
            dap.dap("continue", threadId=tid)
            dap.event("continued")
            dap.event("output")
            dap.dap("variables", variablesReference=ref, fails=True)
        dap.dap("disconnect")
    print("PASS live condition fields, CLOS instance identity and expiry")


def test_stepping():
    with process("--dap") as dap:
        start(dap, program=FIXTURE.with_name("step.lisp"))
        for op in ("stepIn", "next", "stepOut", "continue"):
            event = dap.event("stopped")
            assert event["reason"] == "step", event
            tid = event["threadId"]
            frame = dap.dap("stackTrace", threadId=tid, levels=1)["stackFrames"][0]
            if op in ("next", "stepOut"):
                assert frame["name"] == "STEP-DEMO", frame
            dap.dap(op, threadId=tid)
            dap.event("continued")
        dap.event("terminated")
        assert any("Stepped: 23" in e["body"]["output"] for e in dap.events if e["event"] == "output")
        dap.dap("disconnect")
    print("PASS SBCL step into, next, out and continue")


def test_history(dap, paused):
    names = ["history-run", "history-echo", "history-abort"]
    dap.dap("sextant/setTrace", functions=names, capture={"arguments": [1], "returns": [1, 2]})
    dap.dap("sextant/setTrace", functions=names, capture={"arguments": [12]}, fails=True)
    dap.dap("evaluate", context="repl", expression='(history-run "omit-me" (copy-seq "abc"))')
    tid = dap.event("stopped")["threadId"]
    assert dap.dap("sextant/traceTree", threadId=paused)["calls"] == []
    view = dap.dap("sextant/inspectionTrace", threadId=tid)
    outer, echo, aborted = view["calls"]
    assert [c["depth"] for c in view["calls"]] == [0, 1, 1]
    assert outer["status"] == "active" and aborted["status"] == "unwind"
    assert echo["parentId"] == aborted["parentId"] == outer["callId"]
    assert echo["status"] == "return" and echo["startUs"] >= outer["startUs"]
    assert echo["durationUs"] >= 0 and "durationUs" not in outer
    loc = echo["definition"]
    assert "(defun history-echo" in Path(loc["path"]).read_text().splitlines()[loc["line"] - 1]
    assert "omit-me" not in str(view["calls"]) and "omit-me" not in str(view["events"])
    assert [s["index"] for s in echo["returns"]] == [1, 2]
    assert echo["arguments"][0]["matches"][0]["evidence"] == "sameObject"
    assert echo["returns"][0]["value"] == echo["returns"][1]["value"] == '"abc"'
    assert "matches" not in echo["returns"][1]  # identical printed strings, distinct objects
    locals_ = {b["name"]: b for b in view["frames"][0]["bindings"]}
    assert locals_["SAME"]["value"] == '"Zbc"'
    for name, index in (("SAME", 1), ("COPY", 2)):
        match, = [m for m in locals_[name]["matches"] if m["role"] == "return"]
        assert (match["evidence"], match["callId"], match["index"]) == ("sameObject", echo["callId"], index)
    dap.dap("continue", threadId=tid, singleThread=True)
    dap.event("continued")
    assert ":DONE" in dap.event("output")["output"]
    calls = dap.dap("sextant/traceTree", threadId=tid)["calls"]
    assert calls[0]["status"] == "return" and calls[0]["durationUs"] >= echo["durationUs"]
    assert "variablesReference" not in str(calls)
    # Drop the only strong reference in a different worker, then collect without
    # clearing history. The preview must survive, but the application value must not.
    dap.dap("evaluate", context="repl", expression="""
        (defparameter *probe* (let ((data (make-string 1024 :initial-element #\\x)))
                                (history-echo nil data)
                                (sb-ext:make-weak-pointer data)))""")
    assert "*PROBE*" in dap.event("output")["output"]
    dap.dap("evaluate", context="repl",
            expression="(progn (sb-ext:gc :full t) (sb-ext:weak-pointer-value *probe*))")
    assert dap.event("output")["output"].strip() == "NIL"
    expired = dap.dap("sextant/traceTree")["calls"][-1]
    assert expired["arguments"][0]["value"].startswith('"xxx')
    assert all("matches" not in item for item in expired["returns"])
    dap.dap("evaluate", context="repl", expression=":trace --returns=0 history-depth")
    dap.dap("evaluate", context="repl", expression="(history-depth 130)")
    assert dap.event("output")["output"].strip() == "130"
    calls = dap.dap("sextant/traceTree")["calls"]
    assert len(calls) == 131 and calls[-1]["depth"] == 130
    assert calls[0]["entryMissing"] and calls[0]["returns"][0]["value"] == "130"
    assert all(not row["arguments"] for row in calls)
    print("PASS selected snapshots, object identity vs copies, unwind, timing, source and ring rollover")


def test_async(dap):
    names = ["async-submit", "async-work", "async-finish"]
    dap.dap("sextant/setTrace", functions=names, capture={"arguments": [0], "returns": [0]})
    dap.dap("evaluate", context="repl", expression="(async-flow)")
    worker = dap.event("stopped")["threadId"]
    view = dap.dap("sextant/inspectionTrace", threadId=worker)
    request = view["requestId"]
    submit, work, nested, finish = view["calls"]
    assert request and all(c["requestId"] == request for c in view["calls"] + view["events"])
    assert submit["threadId"] != worker and submit["status"] == "return"
    assert work["threadId"] == finish["threadId"] == worker
    assert work["parentId"] == submit["callId"] and finish["parentId"] == nested["parentId"] == work["callId"]
    assert [c.get("handoff", False) for c in view["calls"]] == [False, True, False, True]
    assert work["startUs"] >= submit["startUs"] + submit["durationUs"]
    assert any(m["callId"] == submit["callId"] and m["evidence"] == "sameObject"
               for m in work["arguments"][0]["matches"])
    assert finish["status"] == "active" and view["frames"][0]["name"] == "ASYNC-FINISH"
    assert dap.dap("sextant/traceTree", requestId=request)["calls"] == view["calls"]
    local = dap.dap("sextant/traceTree", threadId=worker, requestId=request)["calls"]
    assert local[0]["parentMissing"] and len(local) == 3
    assert dap.dap("sextant/trace", requestId=request)["events"] == view["events"]
    all_calls = dap.dap("sextant/traceTree")["calls"]
    roots = [c for c in all_calls if c["depth"] == 0]
    assert len(roots) == 2 and roots[0]["requestId"] != roots[1]["requestId"]
    owners = {c["callId"]: c["requestId"] for c in all_calls}
    for call in all_calls:
        for item in call["arguments"] + call["returns"]:
            assert all(owners[m["callId"]] == call["requestId"] for m in item.get("matches", []))
    report = dap.dap("evaluate", context="repl", frameId=view["frames"][0]["id"], expression=":trace")["result"]
    assert "handoff" in report and all(f"request {request} " in line for line in report.splitlines())
    dap.dap("continue", threadId=worker, singleThread=True)
    dap.event("continued")
    assert dap.event("stopped")["threadId"] == worker
    clean = dap.dap("sextant/inspectionTrace", threadId=worker)
    assert not clean.get("requestId") and len(clean["calls"]) == 1
    assert not clean["calls"][0]["parentId"] and "matches" not in clean["calls"][0]["arguments"][0]
    dap.dap("continue", threadId=worker, singleThread=True)
    dap.event("continued")
    assert ":FINISHED" in dap.event("output")["output"]
    # The next log reuses call IDs. A queued token must not point into it.
    dap.dap("sextant/setTrace", functions=names)
    dap.dap("evaluate", context="repl", expression="""
        (sextant.runtime:with-trace-context (*saved-context*)
          (async-submit :expired))""")
    assert ":EXPIRED" in dap.event("output")["output"]
    expired, = dap.dap("sextant/traceTree")["calls"]
    assert not expired["parentId"] and "requestId" not in expired and "handoff" not in expired
    print("PASS async worker and event-loop handoffs, request isolation, unwind and stale tokens")


def test_effects(dap):
    dap.dap("sextant/setTrace", functions=["effect-write", "effect-delivery"],
            capture={"arguments": [], "returns": []})
    dap.dap("evaluate", context="repl", expression="(exercise-effects)")
    assert ":EFFECTS-CHECKED" in dap.event("output")["output"]
    calls = dap.dap("sextant/traceTree")["calls"]
    first, one, second, two, cancelled = calls
    assert len({c["requestId"] for c in calls}) == 3
    assert two["callId"] < one["callId"] and not cancelled["depth"]
    for writer, delivery in [(first, one), (second, two)]:
        assert delivery["requestId"] == writer["requestId"] and delivery["parentId"] == writer["callId"]
        assert delivery["boundary"] == "lattice.effect" and delivery["handoffDelayUs"] >= 0
    assert all(not c["arguments"] and not c["returns"] for c in calls)
    print("PASS Lattice coalescing, out-of-order delivery and disposal, no snapshots")


def test_runtime():
    with subprocess.Popen(["sbcl", "--noinform", "--non-interactive", "--load", "tests/runtime.lisp"],
                          stdout=subprocess.PIPE, text=True) as application:
        try:
            path = Path(application.stdout.readline().strip())
            assert path.is_socket() and path.parent.stat().st_mode & 0o077 == 0, path
            with process("--connect-runtime", str(path)) as dap:
                start(dap, launch=False)
                tid = dap.event("stopped")["threadId"]
                frames = dap.dap("stackTrace", threadId=tid)["stackFrames"]
                frame = next(f for f in frames if f["name"] == "APPLICATION-REQUEST")
                scope = dap.dap("scopes", frameId=frame["id"])["scopes"][0]
                values = variables(dap, scope["variablesReference"])
                payload = variables(dap, values["PAYLOAD"]["variablesReference"])
                if os.getenv("SEXTANT_TEST_FRAMEWORKS"):
                    datom, cell, component = [variables(dap, payload[f"[{i}]"]["variablesReference"])
                                              for i in range(3)]
                    assert datom["Transaction"]["value"] == "92"
                    assert cell["Cached value"]["value"] == "42" and cell["Inputs"]["variablesReference"]
                    assert component["Component ID"]["value"] == '"demo"'
                    test_effects(dap)
                else:
                    assert payload["[0]"]["value"] == "17"
                test_history(dap, tid)
                test_async(dap)
                dap.dap("sextant/setTrace", functions=["read-weight", "fixture-weight"])
                dap.dap("evaluate", context="repl", expression="(read-weight 42)")
                assert dap.event("output")["output"].strip() == "NIL"
                events = dap.dap("sextant/trace")["events"]
                assert [e["kind"] for e in events] == ["call", "call", "return", "return"], events
                assert events[1]["parentId"] == events[0]["callId"]
                assert events[2]["values"] == ["NIL", ":MISSING"]
                assert "FIXTURE-WEIGHT NIL" in dap.dap("evaluate", context="repl", expression=":trace")["result"]
                dap.dap("evaluate", context="repl", expression="(dotimes (n 100) (read-weight n))")
                dap.event("output")
                history = dap.dap("sextant/trace")["events"]
                assert len(history) == 256 and history[-1]["seq"] == 404
                dap.dap("evaluate", context="repl", expression=":untrace")
                assert not dap.dap("sextant/trace")["events"]
                assert not dap.dap("sextant/traceTree")["calls"]
                dap.dap("disconnect")
            assert application.stdout.readline().startswith("resumed ")
            assert application.wait(timeout=6) == 0 and not path.exists()
        finally:
            if application.poll() is None:
                application.kill()
    print("PASS independent SBCL runtime, private Unix socket and detach cleanup")


if __name__ == "__main__":
    test_forms()
    test_shared()
    with process("--dap") as peer:
        start(peer)
        thread, frame, obj, _ = examine(peer)
        if peer.dap("stackTrace", threadId=thread, levels=1)["stackFrames"][0]["canRestart"]:
            peer.dap("restartFrame", frameId=frame)
            peer.event("continued")
            same, new_frame, _, _ = examine(peer)
            assert same == thread and new_frame != frame
            peer.dap("scopes", frameId=frame, fails=True)
        peer.dap("continue", threadId=thread)
        peer.event("continued")
        peer.event("terminated")
        peer.dap("variables", variablesReference=obj, fails=True)
        peer.dap("disconnect")
    print("PASS standalone DAP, resume and handle expiry")
    test_breakpoints()
    test_condition_inspection()
    test_stepping()
    test_runtime()
