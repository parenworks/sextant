"""End-to-end Fluxion exercise. Run via make test-triage with a current Sextant."""
from pathlib import Path
import subprocess

from debug import process, start, variables


ROOT = Path(__file__).resolve().parents[1]
APP = ROOT / "examples" / "triage"
RUN = ["sbcl", "--noinform", "--non-interactive", "--load", str(APP / "run.lisp")]


def check_edits(filename, mistakes, *options):
    path = APP / filename
    original = path.read_text()
    doc = dict(uri=path.as_uri())
    with process(*options) as lsp:
        lsp.lsp("initialize", dict(rootUri=APP.as_uri(), capabilities={}))
        lsp.lsp("initialized", {}, True)
        version = 0

        def edit(text):
            nonlocal version
            version += 1
            info = dict(**doc, version=version)
            if version == 1:
                lsp.lsp("textDocument/didOpen", dict(textDocument=dict(
                    **info, languageId="lisp", text=text)), True)
            else:
                lsp.lsp("textDocument/didChange", dict(textDocument=info,
                                                       contentChanges=[dict(text=text)]), True)
            # Wait for the debounced notification, as an editor would. Never save broken code.
            while True:
                note = lsp.read()
                if note.get("method") == "textDocument/publishDiagnostics" and note["params"]["uri"] == doc["uri"]:
                    return note["params"]["diagnostics"]

        assert edit(original) == []
        for before, after, code in mistakes:
            assert original.count(before) == 1
            broken = original.replace(before, after)
            diagnostics = edit(broken)
            assert [item.get("code") for item in diagnostics] == [code], diagnostics
            issue = diagnostics[0]
            if code == "unresolved-action":
                actions = lsp.lsp("textDocument/codeAction", dict(
                    textDocument=doc, range=issue["range"], context=dict(diagnostics=diagnostics)))
                fix = next(a for a in actions if a["title"].lower().endswith(":rescore"))
                change, = fix["edit"]["changes"][doc["uri"]]
                span = change["range"]
                lines = broken.splitlines(keepends=True)
                row = span["start"]["line"]
                lines[row] = (lines[row][:span["start"]["character"]] + change["newText"]
                              + lines[row][span["end"]["character"]:])
                assert "".join(lines) == original
            assert edit(original) == []
            print(f"PASS {filename}: {code} detected and cleared: {issue['message']}")
        lsp.lsp("textDocument/didClose", dict(textDocument=doc), True)
        lsp.lsp("shutdown")
        lsp.lsp("exit", notify=True)


def check_import(restart, expected, deferred=False):
    command = [*RUN, "--end-toplevel-options", "--debug"]
    if deferred:
        command.append("--async")
    with subprocess.Popen(command,
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as app:
        try:
            path = next(line.split()[1] for line in app.stdout if line.startswith("Socket: "))
            with process("--connect-runtime", path) as dap:
                start(dap, launch=False)
                functions = ["triage::priority-weight"]
                if deferred:
                    functions.extend(["triage::publish-priority", "triage::import-project"])
                dap.dap("sextant/setTrace", functions=functions)
                app.stdin.write("\n")
                app.stdin.flush()
                event = dap.event("stopped")
                assert event["reason"] == "exception" and "TYPE-ERROR" in event["description"], event
                tid = event["threadId"]
                frame = dap.dap("stackTrace", threadId=tid, levels=1)["stackFrames"][0]
                source = APP / "board.lisp"
                assert frame["name"] == "RESCORE" and frame["source"]["path"] == str(source), frame
                assert "(* issues weight)" in source.read_text().splitlines()[frame["line"] - 1], frame
                fid = frame["id"]
                trace = dap.dap("sextant/inspectionTrace", frameId=fid)
                top, action, caller = trace["frames"][:3]
                assert top["expression"] == "(* issues weight)" and top["id"] == fid, top
                assert "HANDLE-ACTION" in action["name"] and action["expression"].startswith("(rescore "), action
                assert caller["name"] == "IMPORT-PROJECT" and caller["expression"].startswith("(fx:handle-action "), caller
                if deferred:
                    writer, importer, lookup = trace["calls"]
                    assert writer["status"] == "return" and writer["threadId"] != tid
                    assert writer["function"] == "TRIAGE::PUBLISH-PRIORITY"
                    assert importer["threadId"] == tid and importer["parentId"] == writer["callId"]
                    assert importer["boundary"] == "lattice.effect" and importer["handoff"]
                    assert importer["handoffDelayUs"] >= 0 and "boundary" not in lookup
                    assert lookup["parentId"] == importer["callId"]
                    assert all(c["requestId"] == trace["requestId"] for c in trace["calls"])
                    assert dap.dap("sextant/traceTree", requestId=trace["requestId"])["calls"] == trace["calls"]
                    print("PASS settled Lattice effect linked to returned writer on another thread")
                else:
                    assert [e["values"] for e in trace["events"]] == [[":URGENT"], ["NIL"]]
                    lookup, = trace["calls"]
                assert lookup["function"] == "TRIAGE::PRIORITY-WEIGHT"
                assert Path(lookup["definition"]["path"]) == APP / "score.lisp"
                bindings = {b["name"]: b for b in top["bindings"]}
                board_link, = [m for m in bindings["BOARD"]["matches"] if m["role"] == "binding"]
                if deferred:
                    assert any(m.get("callId") == importer["callId"] and m["evidence"] == "sameObject"
                               for m in bindings["BOARD"]["matches"])
                assert board_link["evidence"] == "sameObject" and board_link["frameId"] == action["id"]
                for name, role in (("WEIGHT", "return"), ("LABEL", "argument")):
                    link, = [m for m in bindings[name]["matches"] if m["role"] == role]
                    assert link["evidence"] == "possible" and link["callId"] == lookup["callId"]
                for entry, names in [(action, {"BOARD", "PARAMS"}), (caller, {"BOARD", "LABEL"})]:
                    mapped = {v["name"] for v in entry["bindings"] if "bindingRange" in v}
                    assert names <= mapped, entry
                    labels = dap.dap("sextant/inlineValues", frameId=entry["id"],
                                     path=str(source), text=source.read_text())["values"]
                    assert names <= {v["text"].split()[0] for v in labels}, labels
                fields = dap.dap("scopes", frameId=fid)["scopes"]
                locals_ = variables(dap, fields[0]["variablesReference"])
                assert locals_["LABEL"]["value"] == ":URGENT" and locals_["ISSUES"]["value"] == "3"
                inline = dap.dap("sextant/inlineValues", frameId=fid, path=str(source), text=source.read_text())
                assert any(v["text"] == "WEIGHT = NIL (matches error datum)" for v in inline["values"]), inline
                board = variables(dap, locals_["BOARD"]["variablesReference"])
                assert board["Component ID"]["value"] == '"triage"', board
                cell = variables(dap, board["SCORE-CELL%"]["variablesReference"])
                assert cell["Cached value"]["value"] == "6", cell
                call, result = [e for e in dap.dap("sextant/trace", threadId=tid)["events"]
                                if e["callId"] == lookup["callId"]]
                assert call["values"] == [":URGENT"] and result["values"] == ["NIL"]
                assert dap.dap("evaluate", frameId=fid, context="repl",
                               expression="(* issues (priority-weight :critical))")["result"] == "12"
                restarts = dap.dap("sextant/restarts", frameId=fid)["restarts"]
                index = next(r["index"] for r in restarts if r["name"] == restart)
                dap.dap("sextant/invokeRestart", frameId=fid, index=index)
                dap.event("continued")
            output = app.stdout.read()
            assert app.wait(timeout=5) == 0 and f"Priority score: {expected}\n" in output, output
            assert not Path(path).exists()
            print(f"PASS :URGENT -> NIL at board.lisp:{frame['line']}; "
                  f"previous score 6; {restart} rendered {expected}")
        finally:
            if app.poll() is None:
                app.kill()


if __name__ == "__main__":
    output = subprocess.check_output(RUN, text=True, timeout=30)
    assert "Priority score: 6\n" in output and "Priority score: 12\n" in output, output
    print("PASS valid inputs: :HIGH = 6, :CRITICAL = 12")
    check_edits("score.lisp", [
        ("(count :open states)", "(length :open states)", "wrong-argument-count"),
        ("(:critical 4)))", "(:critical 4))", "unbalanced-parens"),
    ])
    check_edits("board.lisp", [("/triage/rescore", "/triage/resocre", "unresolved-action")],
                "--no-compile", "--module", str(ROOT / "extensions/fluxion/sextant-fluxion.asd"))
    check_import("USE-NORMAL-PRIORITY", 3)
    check_import("KEEP-PREVIOUS-SCORE", 6)
    check_import("USE-NORMAL-PRIORITY", 3, deferred=True)
