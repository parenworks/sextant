"""Show a real core-only debugging session, using the same protocol as an editor."""
import subprocess
import sys

from debug import FIXTURE, SERVER, process, start, variables


def walkthrough():
    version = subprocess.check_output([SERVER, "--version"], text=True).strip()
    with process("--no-compile") as lsp:
        info = lsp.lsp("initialize", {"capabilities": {}})["serverInfo"]
        lsp.lsp("initialized", {}, True)
        modules = lsp.lsp("sextant/extensions", {})
        if not version.startswith(f"{info['name']} {info['version']} ") or modules["active"]:
            raise ValueError("Expected matching CLI and LSP versions with no active providers.")
        print(f"{version} | Core only")
        lsp.lsp("shutdown")
        lsp.lsp("exit", notify=True)

    print(f"\n1. Launch {FIXTURE.name}. The type error is intentional.")
    with process("--dap") as dap:
        start(dap)
        tid = dap.event("stopped")["threadId"]
        trace = dap.dap("sextant/inspectionTrace", threadId=tid)
        top = trace["frames"][0]
        print(f"   {trace['condition']}")
        print(f"   {top['name']} at {top['source']['name']}:{top['line']}")
        print(f"   {top['expression']}")
        bindings = {item["name"]: item for item in top["bindings"]}
        if top["name"] != "FIXTURE-FAILURE" or not bindings["WEIGHT"].get("matchesDatum"):
            raise ValueError("Expected the missing weight in FIXTURE-FAILURE.")
        print("\n2. Inspect the suspended frame.")
        print(f"   WEIGHT = {bindings['WEIGHT']['value']} (matches the error datum)")
        print(f"   ISSUES = {bindings['ISSUES']['value']}")
        project = bindings["PROJECT"]["variablesReference"]
        print(f"   PROJECT -> NAME = {variables(dap, project)['NAME']['value']}")

        def console(expression):
            return dap.dap("evaluate", frameId=top["id"], context="repl", expression=expression)["result"]

        result = console("(+ issues 1)")
        print(f"   (+ issues 1) => {result}")
        if result != "13":
            raise ValueError("Unexpected live evaluation result.")
        print("\n3. Supply the missing weight using a Lisp restart.")
        line = next((s for s in console(":restarts").splitlines() if ": USE-WEIGHT " in s), None)
        if not line:
            raise ValueError("The USE-WEIGHT restart is missing.")
        restart = f":restart {int(line.split(':', 1)[0])} [3]"
        print(f"   :restarts\n   {line}\n   {restart}")
        console(restart)
        dap.event("continued")
        output = dap.event("output")["output"]
        if "Recovered: 36" not in output:
            raise ValueError(f"Unexpected program output: {output}")
        print("   Recovered: 36")
        dap.event("terminated")
        dap.dap("variables", variablesReference=project, fails=True)
        dap.dap("disconnect")
    print("\nThe old object handle expired. Try the same stop in your editor: docs/FIRST-SESSION.org")


if __name__ == "__main__":
    try:
        walkthrough()
    except (AssertionError, KeyError, ValueError, OSError, subprocess.SubprocessError) as error:
        sys.exit(f"Sextant demo failed: {error}. Run make doctor and rebuild this checkout.")
