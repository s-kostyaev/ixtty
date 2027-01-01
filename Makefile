.PHONY: build test install live-test lint-ast audit clean

build:
	dune build @install

test:
	dune runtest

install:
	dune build @install && dune install

live-test:
	dune build @install
	./test/live/run-live-smoke.sh

lint-ast:
	./scripts/ensure-ast-grep-grammars.sh --langs ocaml,ocamli
	ast-grep test --custom-languages allow --skip-snapshot-tests
	ast-grep scan --custom-languages allow --report-style medium lib bin

audit:
	@auditor="$(HOME)/projects/metaharness/skills/agent-harness-engineering/scripts/harness_audit.py"; \
	if [ -f "$$auditor" ]; then \
	  python3 "$$auditor" . --strict; \
	else \
	  echo "harness_audit.py not found at $$auditor" >&2; exit 1; \
	fi

clean:
	dune clean
