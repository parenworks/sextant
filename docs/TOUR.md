# Sextant 0.5.0 in Emacs

These screenshots show live Emacs sessions with synthetic examples.
The first uses [the same small application](../tests/debug-fixture.lisp)
as `make demo`. Open an image at full size to read individual bindings.

## Follow a failure in Emacs

![Emacs source and Dape Live Trace with the project expanded, weight NIL and three application frames](screenshots/emacs-debug.png)

`FIXTURE-FAILURE` expects a number but received `NIL`. The right pane
shows `ISSUES = 12` and `WEIGHT = NIL`. Expanding `PROJECT` shows its
name and items. The caller holds the **same object**. The two equal
weights are only a **possible** match, not evidence of an assignment.
Evaluate `(+ issues 1)` in that frame to get `13`. In the Dape REPL,
enter `:restarts` and check the index of `USE-WEIGHT`. In the pictured
session it is 0, so `:restart 0 [3]` prints `Recovered: 36`. Continue
alone would not have supplied the missing weight.

## Complete a qualified name in Emacs

![Corfu completes cl:mapc in an Eglot buffer while Flymake lists two Sextant warnings](screenshots/emacs-eglot.png)

The completion menu offers `mapcar` without replacing the `cl:` prefix.
The warnings are independent: `length` received an extra argument on
line 21 and `issue-limit` is unbound on line 27. Eglot provides the LSP
connection, Corfu displays the choices and Flymake lists the diagnostics.

## Trace a request across workers

![Emacs Live Trace links the stopped RESCORE call to a returned writer through a Lattice effect](screenshots/emacs-lattice.png)

Read the recorded calls at the bottom right. `PUBLISH-PRIORITY` already
returned on thread 2. The `lattice.effect` handoff links that writer to
`IMPORT-PROJECT` on thread 3. `PRIORITY-WEIGHT` returned `NIL` for
`:URGENT`. Only the worker's frame is live. In this session the
`USE-NORMAL-PRIORITY` restart produced a score of 3.

This example uses [Project Triage](../examples/triage/README.org) with
Fluxion and the optional Lattice scheduler adapter. The other examples
need no framework.

[Try it yourself](FIRST-SESSION.org) or read the [debugger reference](DEBUGGING.org).
