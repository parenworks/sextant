.PHONY: build doctor demo install clean test test-emacs test-triage test-jory test-lifecycle
OUTPUT ?= sextant
QUICKLISP_SETUP ?= $(HOME)/quicklisp/setup.lisp
PREFIX ?= $(HOME)/.local
export QUICKLISP_SETUP OUTPUT

build doctor:
	@command -v sbcl >/dev/null || { echo "Sextant: install SBCL and put sbcl on PATH." >&2; exit 1; }
	@sbcl --script scripts/build.lisp $@

demo:
	@test -x "$(OUTPUT)" || { echo "Sextant: run make build first or set OUTPUT=/path/to/sextant." >&2; exit 1; }
	@command -v python3 >/dev/null || { echo "Sextant: install Python 3 for the terminal demo or use docs/DEBUGGING.org." >&2; exit 1; }
	@command -v timeout >/dev/null || { echo "Sextant: install GNU coreutils for timeout." >&2; exit 1; }
	@timeout 30 python3 -B tests/first_session.py "$(OUTPUT)"

install:
	@test -x "$(OUTPUT)" || { echo "Sextant: run make build before make install." >&2; exit 1; }
	install -d "$(DESTDIR)$(PREFIX)/bin"
	install -m 755 "$(OUTPUT)" "$(DESTDIR)$(PREFIX)/bin/sextant"

test:
	@set -eu; dir=$$(mktemp -d); \
	  trap 'rm -f "$$dir/sextant"; rmdir "$$dir"' EXIT; \
	  $(MAKE) build OUTPUT="$$dir/sextant"; \
	  $(MAKE) demo OUTPUT="$$dir/sextant"; \
	  python3 -B tests/modules.py "$$dir/sextant"; \
	  timeout 30 python3 -B tests/language.py "$$dir/sextant"; \
	  timeout 45 python3 -B tests/debug.py "$$dir/sextant"
	$(MAKE) test-lifecycle
	sbcl --non-interactive \
		--load scripts/quicklisp.lisp \
		--eval '(push (truename "./") asdf:*central-registry*)' \
		--eval '(dolist (dir (uiop:subdirectories "extensions/")) (push (truename dir) asdf:*central-registry*))' \
		--eval '(ql:quickload :sextant)' \
		--load tests/providers.lisp --load extensions/fluxion/test.lisp

test-lifecycle:
	timeout 60 python3 -Bu tests/lifecycle.py

test-triage test-jory:
	@set -eu; dir=$$(mktemp -d); \
	  trap 'rm -f "$$dir/sextant"; rmdir "$$dir"' EXIT; \
	  $(MAKE) build OUTPUT="$$dir/sextant"; \
	  timeout 90 python3 -Bu tests/$(patsubst test-%,%,$@).py "$$dir/sextant"

test-emacs:
	SEXTANT="$(abspath $(OUTPUT))" emacs -Q --batch -L emacs -l sextant-tests.el \
		-f ert-run-tests-batch-and-exit

clean:
	rm -f sextant
