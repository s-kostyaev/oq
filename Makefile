DUNE ?= dune
OPAM ?= opam
PREFLIGHT_TAG ?= preflight-local

.PHONY: build lint lint-ast test bench ci release-preflight

build:
	$(DUNE) build

lint:
	$(OPAM) lint oq.opam

lint-ast:
	./scripts/ensure-ast-grep-grammars.sh --langs ocaml
	ast-grep test --custom-languages allow --skip-snapshot-tests
	ast-grep scan --custom-languages allow --report-style medium lib bin

test:
	$(DUNE) runtest

bench:
	$(DUNE) exec bench/benchmark_check.exe

ci: build lint test bench
	@if command -v ast-grep >/dev/null 2>&1; then \
		$(MAKE) lint-ast; \
	else \
		echo "Skipping lint-ast (ast-grep not installed)"; \
	fi

release-preflight:
	$(DUNE) build --profile release @install
	bash scripts/release/package_assets.sh "$(PREFLIGHT_TAG)"
	bash scripts/release/verify_packaged_assets.sh "$(PREFLIGHT_TAG)"
