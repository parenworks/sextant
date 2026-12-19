.PHONY: build clean test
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
	  python3 tests/modules.py "$$dir/sextant"
	sbcl --non-interactive \
		--eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' \
		--eval '(push (truename "./") asdf:*central-registry*)' \
		--eval '(push (truename "extensions/fluxion/") asdf:*central-registry*)' \
		--eval '(ql:quickload :sextant-fluxion)' --load extensions/fluxion/test.lisp

clean:
	rm -f sextant
