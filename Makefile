DUNE ?= dune
OPAM ?= opam
PREFLIGHT_TAG ?= preflight-local

.PHONY: build lint test bench ci release-preflight

build:
	$(DUNE) build

lint:
	$(OPAM) lint oq.opam

test:
	$(DUNE) runtest

bench:
	$(DUNE) exec bench/benchmark_check.exe

ci: build lint test bench

release-preflight:
	$(DUNE) build --profile release @install
	bash scripts/release/package_assets.sh "$(PREFLIGHT_TAG)"
	bash scripts/release/verify_packaged_assets.sh "$(PREFLIGHT_TAG)"
