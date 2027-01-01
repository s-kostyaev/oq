# AGENTS.md

`oq` is a pure-OCaml, agent-first CLI for querying Org-mode files and directories with deterministic output.

## Validation Commands

Run from the repository root (prefix with `opam exec --` when your shell does not already load the opam switch):

- Build: `make build` (`dune build`)
- Test suite: `make test` (`dune runtest`)
- Opam lint: `make lint` (`opam lint oq.opam`)
- AST lint: `make lint-ast` (`ast-grep` rule tests and scan; run by `make ci` when `ast-grep` is installed)
- Benchmark gate: `make bench` (`dune exec bench/benchmark_check.exe`)
- Full local CI gate: `make ci`

## Task Routing Map

Read only the documents relevant to your task:

- **Querying Org files efficiently as an agent:** [skills/oq/SKILL.md](skills/oq/SKILL.md) and [docs/agent-playbook.md](docs/agent-playbook.md)
- **CLI exit codes, diagnostic format, and deterministic ordering contracts:** [docs/agent-contract.md](docs/agent-contract.md)
- **Org parser implementation details and supported constructs:** [docs/org-parser-supported-constructs.md](docs/org-parser-supported-constructs.md) and [docs/org-mode-syntax-quick-reference.md](docs/org-mode-syntax-quick-reference.md)
- **Product requirements and query grammar specification:** [docs/PRD-oq-v1.md](docs/PRD-oq-v1.md)
- **CI gates and latency benchmark thresholds:** [docs/ci-gates.md](docs/ci-gates.md) and [docs/performance-notes.md](docs/performance-notes.md)
- **GitHub workflow and release packaging:** [docs/gh-operations.md](docs/gh-operations.md) and [docs/release-flow.md](docs/release-flow.md)
- **Historical milestone plan:** [implementation_plan.md](implementation_plan.md)

## Engineering & Safety Rules

1. Run `make ci` (build, `opam lint`, all tests, and benchmark gate) before finalizing any code change.
2. Preserve deterministic ordering, exit-code classes (`0` success, `1` query/usage, `2` I/O/path, `3` parse coverage), and UTF-8 / Unicode NFC invariants.
3. Add deterministic regression tests in `test/` for every bug fix or behavior change.
4. Keep commits focused with clear messages. Do **not** run `git push` unless explicitly requested by the user.
