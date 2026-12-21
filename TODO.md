# TODO

## Editing checks for 0.5

`make test` runs `tests/language.py` over stdio against the built server.

- [x] Locate reader errors and repeated compiler-warning tokens in the right form, including UTF-16 columns.
- [x] Complete short, qualified and partially edited names. Report truncated lists and return arrays for empty results.
- [x] Keep completion previews to a signature and summary. Preserve full documentation on hover.
- [x] Resolve source-only packages and same-name siblings. Keep indexing after a missing dependency in a function body.
- [x] Negotiate snippet support and preserve existing parentheses.

## Remaining limits

- When SBCL gives no source path, a name search cannot reliably distinguish repeated occurrences.
- Static indexing does not run arbitrary reader macros or expand generated declarations. A missing package in a complex header may prevent indexing that declaration.
- Static package visibility uses literal `defpackage` exports when available. Load the system for dynamic exports and package-local nicknames.

See `docs/RELEASE.org` for integration and packaging checks.
