.PHONY: build clean test test-emacs test-triage test-jory test-lifecycle
OUTPUT ?= sextant

build:
	sbcl --non-interactive \
		--eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' \
		--eval '(push (truename "./") asdf:*central-registry*)' \
		--eval '(ql:quickload :sextant)' \
		--eval '(sb-ext:save-lisp-and-die "$(OUTPUT)" :toplevel #'"'"'sextant:main :executable t :save-runtime-options t :compression t)'

test:
	@set -eu; dir=$$(mktemp -d); \
	  trap 'rm -f "$$dir/sextant"; rmdir "$$dir"' EXIT; \
	  $(MAKE) build OUTPUT="$$dir/sextant"; \
	  python3 -B tests/modules.py "$$dir/sextant"; \
	  timeout 30 python3 -B tests/language.py "$$dir/sextant"; \
	  timeout 45 python3 -B tests/debug.py "$$dir/sextant"
	$(MAKE) test-lifecycle
	sbcl --non-interactive \
		--eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' \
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
