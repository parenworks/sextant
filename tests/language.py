"""Black-box editing checks against the built stdio server."""
from debug import process


DOC = {"uri": "file:///project/editing.lisp"}


def position(line, prefix):
    return {"line": line, "character": len(prefix.encode("utf-16-le")) // 2}


def span(line, before, token):
    return {"start": position(line, before), "end": position(line, before + token)}


def open_buffer(lsp, text, capabilities=None):
    lsp.lsp("initialize", dict(capabilities=capabilities or {}))
    lsp.lsp("initialized", {}, True)
    lsp.lsp("textDocument/didOpen", dict(textDocument=dict(**DOC, text=text, version=1,
                                                            languageId="lisp")), True)


def close(lsp):
    lsp.lsp("textDocument/didClose", dict(textDocument=DOC), True)
    lsp.lsp("shutdown")
    lsp.lsp("exit", notify=True)


def test_diagnostics():
    # Each marker delimits the exact expected token. The earlier good
    # occurrences are intentional: a file-wide symbol search is not enough.
    examples = [
        ("wrong-argument-count", '(defun good (x) (length x))\n(defun bad ()\n'
                                 '  (list "\U0001f30d" (|length| 1 2)))'),
        ("unused-variable", "(defun good (x) x)\n(defun bad (|x|) 1)"),
        ("unbalanced-parens", "; comment\n  |(|defun missing (x)\n  (1+ x)\n"),
        ("reader-error", "(defun good () 1)\n  |)|\n"),
        ("reader-error", "(defun missing ()\n  (|unknown-fixture:run| 1))"),
    ]
    with process() as lsp:
        for version, (code, marked) in enumerate(examples, 1):
            before, token, after = marked.split("|")
            text = before + token + after
            if version == 1:
                open_buffer(lsp, text)
            else:
                lsp.lsp("textDocument/didChange", dict(textDocument=dict(**DOC, version=version),
                                                       contentChanges=[dict(text=text)]), True)
            note = lsp.read()
            assert note["method"] == "textDocument/publishDiagnostics", note
            issue, = note["params"]["diagnostics"]
            assert issue["code"] == code, issue
            assert issue["range"] == span(before.count("\n"), before.split("\n")[-1], token), issue
        close(lsp)
    print("PASS exact compiler and reader ranges, repeated symbols and UTF-16 columns")


def test_completion():
    long_doc = "Public lookup.\n\n    " + "Detailed notes. " * 40 + "End of full documentation."
    definitions = ('(defpackage #:lab/api (:use #:cl) (:export #:lookup-all))\n'
                   '(in-package :lab/api)\n'
                   f'(defun lookup-all (x) "{long_doc}" x)\n'
                   '(defun lookup-private (x) "Internal lookup." (not-loaded:helper x))\n'
                   '(in-package :lab/other)\n'
                   '(defun lookup-all (y) "Sibling lookup." y)\n')
    lines = ["(look)", "(lab/api:look)", "(lab/api::look)", "(lab/api:lookup-all)",
             "(unknown-fixture:lookup-all)", "(cl:mapc)", "(sextant.runtime:with-)",
             "(cl:)", "(cl:zzzzzzz)", "(", "(l)", '(list "\U0001f30d" (cl:mapBROKEN))', "(defu)"]
    with process("--no-compile") as lsp:
        open_buffer(lsp, definitions + "\n".join(lines))

        def at(index, method="completion", prefix=None):
            line = lines[index]
            if prefix is None:
                prefix = line.removesuffix(")")
            return lsp.lsp("textDocument/" + method, dict(
                textDocument=DOC, position=position(definitions.count("\n") + index, prefix)))

        def resolve(item):
            return lsp.lsp("completionItem/resolve", item)["documentation"]["value"]

        local = next(i for i in at(0)["items"] if i["label"] == "lookup-all")
        public, = at(1)["items"]
        assert public["label"] == "lookup-all" and public["detail"] == "lab/api"
        internal = {i["label"]: i for i in at(2)["items"]}
        assert set(internal) == {"lookup-private", "lookup-all"}
        assert "Internal lookup." in resolve(internal["lookup-private"])
        assert "Sibling lookup." in resolve(local)
        preview = resolve(public)
        assert preview.startswith("(lookup-all x)\nPublic lookup.") and preview.endswith("..."), preview
        assert len(preview) <= 325 and preview.count("\n") == 1
        assert "End of full documentation." in at(3, "hover")["contents"]["value"]
        assert at(3, "definition")["range"]["start"] == position(2, "(defun ")
        assert not at(4)["items"] and not at(4, "hover") and not at(4, "definition")
        assert "mapcar" in {i["label"] for i in at(5)["items"]}
        assert "with-debugging" in {i["label"] for i in at(6)["items"]}
        broad = at(7)
        assert broad["isIncomplete"] and len(broad["items"]) == 50
        assert at(8)["items"] == [] and at(9)["items"] == []
        assert "lookup-all" in {i["label"] for i in at(10)["items"]}
        assert not any(i.get("insertTextFormat") == 2 for i in at(12)["items"])
        before = '(list "\U0001f30d" (cl:'
        item = next(i for i in at(11, prefix=before + "map")["items"] if i["label"] == "mapcar")
        assert item["textEdit"] == dict(range=span(definitions.count("\n") + 11, before, "mapBROKEN"),
                                        newText="mapcar"), item
        edit = item["textEdit"]
        lsp.lsp("textDocument/didChange", dict(textDocument=dict(**DOC, version=2),
                                               contentChanges=[dict(range=edit["range"], text=edit["newText"])]), True)
        assert "common-lisp:mapcar" in at(11, "hover", before + "map")["contents"]["value"]
        close(lsp)
    print("PASS qualified completions, visibility, compact source docs, cursor edits and package isolation")


def test_snippets():
    with process("--no-compile") as lsp:
        open_buffer(lsp, "(defu)\n(unwind-", dict(textDocument=dict(
            completion=dict(completionItem=dict(snippetSupport=True)))))
        for line, prefix, expected in [(0, "defu", "defun ${1:name} (${2:args})\n  ${3:body}"),
                                       (1, "unwind-", "unwind-protect\n  ${1:protected}\n  ${2:cleanup})")]:
            reply = lsp.lsp("textDocument/completion", dict(textDocument=DOC, position=position(line, "(" + prefix)))
            snippet, = [i for i in reply["items"] if i["kind"] == 15]
            assert snippet["textEdit"] == dict(range=span(line, "(", prefix), newText=expected)
        close(lsp)
    print("PASS negotiated multiline snippets with and without paired parentheses")


if __name__ == "__main__":
    test_diagnostics()
    test_completion()
    test_snippets()
