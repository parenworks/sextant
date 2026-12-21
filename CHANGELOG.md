# Sextant 0.5.0

Follow a failing Common Lisp call from its source expression to its live
bindings, then supply a replacement value through an application restart.
If a request crossed a thread boundary, the recorded call tree can show
the function that scheduled the work even after that function returned.

## Try it

![Emacs showing a stopped function, its callers and an expanded live object](docs/screenshots/emacs-debug.png)

See the [Emacs screenshot tour](docs/TOUR.org) for Eglot completion,
live Dape inspection and a Lattice callback.

From the extracted source directory on Linux with SBCL, Quicklisp, GNU
Make, Python 3.9+ and GNU coreutils:

```sh
make doctor build
./sextant --version
make demo
```

Expect `Recovered: 36`. Follow [Your first session](docs/FIRST-SESSION.org)
to repeat the exercise in your editor. No framework, database or mail
service is needed.

## Changes since 0.4.0

- Launch a trusted Lisp file or attach to an opt-in private runtime socket.
  Inspect SBCL frames and objects, evaluate in the selected frame, step
  through instrumented code and invoke Lisp restarts with JSON arguments.
- Inspect live values with Emacs and Dape. Follow recorded calls, selected
  snapshots and callback handoffs. An optional Lattice scheduler adapter
  carries the logical request across deferred Fluxion effects.
- Choose from seven optional language providers: ASDF, Fluxion, Kairos,
  Lattice, Parenscript, PostgreSQL and Spinneret. Select profiles per
  project with Eglot.
- Complete package-qualified names and source-only definitions. The bundled
  Eglot client preserves the package prefix when filtering choices. Diagnostic
  ranges use compiler paths and UTF-16 positions when available.
- Release suspended workers on editor loss, expire live handles on resume
  and avoid attributing new calls to obsolete source after `defun`.
- Build without a personal Lisp init file or Swank. Check dependencies
  with `make doctor` and stage an installation with `DESTDIR`.

## Upgrade and compatibility

| Component | Matching version |
| --- | --- |
| Server and application runtime | Sextant 0.5.0 |
| Emacs and Vim integrations | Included in this source archive |
| Neovim | sextant.nvim 0.1.0 |
| Devin and VS Code | sextant-lsp 0.1.0 |

The experimental LSP protocol version stays at 1. Rebuild the executable
and update trusted modules together. Fluxion language support now requires
the optional provider. The LSP process no longer starts a TCP debugger by
default. Prefer private socket attachment.

## Limits

Tested on Linux with SBCL 2.6.11. Debugging depends on SBCL internals.
Optimized or inlined calls can hide values. Source breakpoints stop at
function entry. History retains 256 events, not complete objects or a
replayable image. Each stop allows 4,096 scope and object references.
Equal scalar values suggest a connection but do not prove an assignment.
Compiled diagnostics, modules and debugger evaluations require trusted
code. See [debugging](docs/DEBUGGING.org) and [static analysis limits](TODO.md).
