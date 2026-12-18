# Supported Org-Mode Constructs in the oq Parser

This document records the actual parser support at the `Oq.Org.parse_string` level.
Source of truth: implementation in `lib/oq.ml` and coverage tests in `test/org_parser_indexing.ml`.

## Supported

1. Headings `*`, `**`, `***`, and deeper
- Heading level recognition.
- Parent/child hierarchy construction.
- Section range calculation (`section_source`).
- Space or tab is accepted after the star prefix.
- References: `Oq.Org.parse_heading_line`, `Oq.Org.parse_string` (`add_heading` and section span computation) in `lib/oq.ml`.

2. Heading components
- TODO keyword (based on active TODO config).
- Priority cookie in the form `[#A]`.
- Trailing tags in the form `:tag1:tag2:`.
- Trailing tags are recognized when separated by spaces or tabs.
- Tags-only headings are supported (for example `* :work:docs:`).
- Reference: `Oq.Org.parse_heading_parts` and `Oq.Org.split_title_and_tags` in `lib/oq.ml`.

3. Keyword lines `#+KEY: VALUE`
- Generic file-level keyword parsing.
- Keyword markers must start at column 1; indented `#+...` lines are treated
  as regular text.
- `#+TODO: ... | ...` parsing for open/done state groups.
- `#+SEQ_TODO:` and `#+TYP_TODO:` are treated as TODO workflow aliases.
- TODO keywords with fast-key/logging suffixes are normalized
  (for example `TODO(t)`, `WAIT(w@/!)`, `DONE(d!)`).
- Multiple `#+TODO:` lines are merged into one effective workflow config.
- References: `Oq.Org.parse_keyword_line`, `Oq.Org.Todo_config.parse_from_keyword_value`, and `Oq.Org.Todo_config.merge` in `lib/oq.ml`.

4. Comment lines
- Lines starting with `#` (but not `#+...`) are treated as comments and ignored by content indexing.
- References: `lib/oq.ml`, `test/org_parser_indexing.ml`.

5. Planning metadata
- `SCHEDULED: ...`
- `DEADLINE: ...`
- `CLOSED: ...`
- Planning keywords are matched case-insensitively (`scheduled:`/`deadline:`/`closed:` also work).
- Stored as `planning_entry` values with `raw_value`.
- Multiple planning keywords on one line are split correctly into separate values.
- Planning keywords are recognized only on planning lines
  (plain text mentioning `SCHEDULED:` does not create planning entries).
- `.scheduled/.deadline/.closed` without a range include entries even when timestamp
  format is unsupported for date-range filtering.
- References: `Oq.Org.parse_planning_on_line` and `Oq.Org.parse_string` (`add_planning_entries`) in `lib/oq.ml`.

6. Drawers and properties
- Drawer open/close parsing using `:NAME:` and `:END:`.
- Property extraction (`:KEY: VALUE`) from `:PROPERTIES:`.
- Drawer names must be bare (no surrounding/interior whitespace), so fixed-width
  text lines like `: code:` are not treated as drawers.
- Drawer names cannot contain `:`; lines like `:a:b:` are treated as text,
  avoiding false unterminated-drawer errors on plain content.
- Drawer names are limited to `[A-Za-z0-9_-]+`; tokens like `:+1:` are treated
  as text instead of drawer markers.
- Known drawers (`PROPERTIES`/`LOGBOOK`, case-insensitive) are recognized
  when a matching `:END:` appears later in the file.
- Custom `:NAME:` drawers follow the same matching rule, so heading-like lines
  inside a closed drawer stay inside drawer content.
- Drawer markers may be indented with leading whitespace (for example inside
  list context), matching Org behavior.
- Drawer closing marker `:END:` is matched case-insensitively and may be
  indented with leading whitespace once a drawer is open.
- Plain/bracket links inside drawer text are indexed, while keyword-like lines
  (for example `#+LINK: ...`) stay inactive for link extraction.
- Property values in `:PROPERTIES:` drawers are also scanned for links
  (for example `:URL: https://example.com`).
- `.property("KEY")` matching is case-insensitive for property names.
- References: `Oq.Org.parse_drawer_name`, `Oq.Org.parse_drawer_open`, `Oq.Org.is_drawer_end`, and `Oq.Org.parse_property_line` in `lib/oq.ml`.

7. Blocks `#+BEGIN_...` / `#+END_...`
- Indexed block types:
  - `SRC` (optional language),
  - `EXAMPLE`,
  - `QUOTE`,
  - `EXPORT` (optional backend).
- Block markers may be indented with leading whitespace.
- Block headers accept space or tab as separator before optional parameters
  (for example `#+BEGIN_SRC\tocaml`).
- `SRC`/`EXPORT` header arguments after language/backend are tolerated
  (for example `#+BEGIN_SRC emacs-lisp :results output`).
- `SRC` blocks with header arguments and no language are handled as language-less
  (for example `#+BEGIN_SRC :results output`).
- `SRC` blocks with switches and no language are handled as language-less
  (for example `#+BEGIN_SRC -n :results output`, `#+BEGIN_SRC +n :results output`).
- `.code("lang")` matching is case-insensitive (`OCAML` matches `ocaml`).
- `#+END_...` block closing lines tolerate trailing text after block kind.
- Dynamic blocks (`#+BEGIN: ...` / `#+END:`) are treated as opaque regions,
  so unsupported internals do not break parsing.
- Dynamic block closing marker is matched strictly as `#+END:` (case-insensitive),
  so malformed endings like `#+END:foo` do not hide surrounding content.
- Block openings are recognized when a matching closing marker appears later
  in the file, so heading-like lines inside closed blocks stay inside block
  content.
- Unterminated block openings are handled conservatively as plain content
  when no matching close marker exists later.
- Other valid block types (for example `CENTER`, `VERSE`, `COMMENT`) are parsed as opaque regions:
  - they do not fail parsing,
  - they are not added to `index.blocks`.
- Link extraction runs inside non-code block bodies (for example `QUOTE`,
  `CENTER`, dynamic blocks) but remains disabled inside `SRC`/`EXAMPLE`
  and `COMMENT`.
- References: `Oq.Org.parse_block_begin`, `Oq.Org.parse_block_end`, `Oq.Org.parse_dynamic_block_begin`, and `Oq.Org.is_dynamic_block_end` in `lib/oq.ml`.

8. Links in text
- Bracket links: `[[target][description]]` and `[[target]]`.
- Plain links: tokens with URI schemes in the form `scheme://...`
  (for example `https://...`, `HTTPS://...`, `ftp://...`).
- Plain `file:...` and `mailto:...` links are also recognized.
- Plain file links without `file:` prefix are recognized when they look like
  complete paths (for example `./notes.org`, `../docs/spec.org`, `~/notes.org`,
  `~alice/docs/spec.org`, `C:/work/notes.org`, `D:\docs\spec.org`,
  `\\server\share\notes.org`, `/ssh:me@host:/tmp/notes.org`).
- Plain `id:...` and `custom-id:...` links are also recognized.
- Plain `news:...`, `shell:...`, `elisp:...`, `help:...`, `info:...`, `man:...`,
  `woman:...`, `calc:...`, `tel:...`, `sms:...`, and `geo:...` links are also recognized.
- Plain `doi:...` links are also recognized.
- Plain `attachment:...` links are also recognized.
- Plain `coderef:...` links are also recognized.
- Plain `file+sys:...` and `file+emacs:...` links are also recognized.
- Plain `irc:...`, `gnus:...`, `rmail:...`, `docview:...`, and `bbdb:...` links are also recognized.
- Plain `mhe:...`, `wl:...`, `vm:...`, and `vm-imap:...` links are also recognized.
- `#+LINK: abbrev ...` keyword definitions are honored for plain links
  (for example `#+LINK: gh https://github.com/%s` enables `gh:owner/repo`).
- `#+LINK` abbreviations are collected file-wide, so usage order is flexible
  (`gh:owner/repo` can appear before its `#+LINK: gh ...` declaration).
- `#+LINK` inside opaque regions (block bodies and drawer bodies) is ignored
  (only real keyword lines define abbreviations).
- Indented keyword-like lines (for example `  #+LINK: ...`) do not define
  abbreviations, but are otherwise treated as plain text for link extraction.
- Plain link tokenization is whitespace-aware (spaces and tabs).
- Angle links `<...>` are parsed before tokenization, so targets with spaces are preserved
  (for example `<https://example.com/path with spaces>` and `<bbdb:R.* Stallman>`).
- Angle-link scanning is resilient to unrelated `<` text earlier on the same line
  (for example `if x < y then <https://example.com>` still indexes the URL).
- Repeated link occurrences are preserved (same target repeated on a line is indexed multiple times).
- Bracket links are not duplicated as plain links.
- Bracket-link scanning skips malformed opening fragments, so a stray `[[`
  before a valid link on the same line does not produce a bogus target.
- Plain links preserve balanced trailing parentheses in URLs.
- Leading punctuation before plain links is trimmed (including `.`), while
  relative file links starting with `./` or `../` are preserved.
- Trailing sentence punctuation like `!` and `?` is trimmed from plain-link targets.
- References: `Oq.Org.extract_bracket_links`, `Oq.Org.extract_angle_links`, `Oq.Org.extract_plain_links`, and `Oq.Org.collect_link_abbreviations` in `lib/oq.ml`.

9. Tables
- Table regions start with lines whose trimmed form begins with `|`.
- Each table row is split into cells by `|`.
- Link extraction runs on table-row text, so plain/bracket links inside cells
  are indexed.
- References: `Oq.Org.is_table_line`, `Oq.Org.parse_table_row`, and `Oq.Org.parse_string` (`finalize_table`) in `lib/oq.ml`.

## Errors and Limitations

1. Structural syntax handling
- Unterminated drawer/block-like openings are handled conservatively as plain
  content when no matching close marker exists later, instead of failing parse.
- References: `lib/oq.ml`, `test/org_parser_indexing.ml`.

2. Indexing scope limitation for blocks
- Only `{SRC, EXAMPLE, QUOTE, EXPORT}` appear in `index.blocks`.
- Opaque block kinds are skipped from block index, but the document still parses.
- References: `lib/oq.ml`, `test/org_parser_indexing.ml`.

3. Encoding
- Invalid UTF-8 input returns `invalid_utf8`.
- UTF-8 BOM at file start is tolerated and ignored.
- References: `Oq.Org.Utf8.is_valid`, `Oq.Org.strip_utf8_bom`, and `Oq.Org.parse_file` (`Io_error` vs `Parse_error`) in `lib/oq.ml`; UTF-8/BOM tests in `test/org_parser_indexing.ml` and `test/audit_regressions.ml`.

## Test Validation

Coverage is validated by `test/org_parser_indexing.ml` and `test/audit_regressions.ml`:
- headings/sections: `duplicate_headings.org` heading and span checks in `test/org_parser_indexing.ml`,
- TODO/planning: `todo_workflows.org`, `todo-fast-keys.org`, `seq-typ-todo.org`, and `todo-multiple-lines.org` checks in `test/org_parser_indexing.ml`,
- properties/drawers: `properties_drawers.org` and `properties-lowercase.org` checks in `test/org_parser_indexing.ml`,
- blocks/links/tables: `blocks_links_tables.org`, opaque/dynamic block, and link-scheme checks in `test/org_parser_indexing.ml`,
- error mapping & I/O separation: `Invalid_utf8` and `Oq.Diagnostic.parse_reason_to_string` checks in `test/org_parser_indexing.ml`, plus `Oq.Org.parse_file` `Io_error` vs `Parse_error` checks in `test/audit_regressions.ml`.
