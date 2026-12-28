# oq

`oq` is an agent-first CLI for querying Org files with deterministic output.

## Features

- Query selectors for Org structure and content (`.headings`, `.section`, `.search`, `.text`, `.todos`, `.scheduled`, etc.).
- Function pipelines with filtering and projection (`filter(...)`, `map(...)`).
- Deterministic date behavior via `--now` (RFC3339) and `--tz` (IANA timezone).
- Directory mode with stable ordering, parse warnings, and strict parse coverage mode.

## Installation

### Homebrew (macOS & Linux, no OCaml required)

```bash
brew install s-kostyaev/tap/oq
```

The bundled agent skill is installed at `$(brew --prefix)/share/oq/skills/oq`.

### Prebuilt Binaries (GitHub Releases, no OCaml required)

Download the archive for your platform (`darwin-arm64` or `linux-x86_64`) from
[GitHub Releases](https://github.com/s-kostyaev/oq/releases/latest):

```bash
tar -xzf oq-v1.1.2-darwin-arm64.tar.gz
install -m 755 oq-v1.1.2-darwin-arm64/oq /usr/local/bin/oq
```

Each archive also includes the agent skill under `share/oq/skills/oq`.

### Build from Source

Requires OCaml `>= 5.1` and dune `>= 3.14`.

```bash
git clone https://github.com/s-kostyaev/oq.git
cd oq
dune build
dune install
```

## Build and Test

```bash
make build   # dune build
make test    # dune runtest
make ci      # build + opam lint + tests + benchmark gate
```

## Usage

```bash
oq [--now RFC3339] [--tz IANA_TZ] [--strict] [--limit N] [--max-bytes BYTES] [--non-zero] FILE_OR_DIR [QUERY]
```

Examples:

```bash
oq notes.org ".tree"
oq notes.org ".tree | .length"
oq notes.org ".tree | filter(.level <= 2) | map(.title)"
oq notes.org ".tree[0:5] | map(.start_line)"
oq notes.org ".headings | map(.title)"
oq notes.org ".section('Inbox', 6:8) | .text"
oq notes.org ".section('Projects') | .todos | map(.title)"
oq notes.org ".todos | filter(.state == 'NEXT') | map(.title)"
oq --now 2026-02-17T08:00:00-08:00 --tz America/Los_Angeles notes.org ".scheduled('next_7d') | map(.title)"
oq --strict notes/ ".headings | .length"
oq --non-zero --limit 20 notes/ ".search('oauth') | .length"
```

## Exit Codes

- `0`: success
- `1`: query or usage error
- `2`: I/O, path, or permission error
- `3`: parse coverage failure

## Documentation

- Product requirements: [docs/PRD-oq-v1.md](docs/PRD-oq-v1.md)
- Agent contract: [docs/agent-contract.md](docs/agent-contract.md)
- Agent query cookbook: [docs/agent-playbook.md](docs/agent-playbook.md)
- Agent skill (low-context querying): [skills/oq/SKILL.md](skills/oq/SKILL.md)
- Org parser supported constructs: [docs/org-parser-supported-constructs.md](docs/org-parser-supported-constructs.md)
- Org syntax quick reference: [docs/org-mode-syntax-quick-reference.md](docs/org-mode-syntax-quick-reference.md)
- CI policy: [docs/ci-gates.md](docs/ci-gates.md)
- Performance notes: [docs/performance-notes.md](docs/performance-notes.md)
- GitHub workflow guidance: [docs/gh-operations.md](docs/gh-operations.md)
- Release pipeline: [docs/release-flow.md](docs/release-flow.md)

## License

MIT. See `LICENSE`.
