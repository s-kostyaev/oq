open Core

let resolve_test_path relative_path =
  let candidates =
    [
      Filename.concat (Filename.dirname __FILE__) relative_path;
      Filename.concat (Stdlib.Sys.getcwd ()) (Filename.concat "test" relative_path);
      Filename.concat (Stdlib.Sys.getcwd ()) relative_path;
    ]
  in
  match List.find candidates ~f:Stdlib.Sys.file_exists with
  | Some path -> path
  | None ->
      failwithf "unable to locate test file %s (checked %s)" relative_path
        (String.concat ~sep:", " candidates) ()

let parse_fixture relative_path =
  let path = resolve_test_path relative_path in
  match Oq.Org.parse_file path with
  | Ok doc -> doc
  | Error (Oq.Org.Io_error { detail; _ }) ->
      failwithf "unexpected io error for %s: %s" relative_path detail ()
  | Error (Oq.Org.Parse_error err) ->
      failwithf "unexpected parse failure for %s: %s (%s)" relative_path
        (Oq.Diagnostic.parse_reason_to_string err.reason)
        err.detail ()

let parse_inline path content =
  match Oq.Org.parse_string ~path content with
  | Ok doc -> doc
  | Error err ->
      failwithf "unexpected parse failure for %s: %s (%s)" path
        (Oq.Diagnostic.parse_reason_to_string err.reason)
        err.detail ()

let run_ok ?now ?tz doc query =
  match Oq.Eval.run_text ?now ?tz ~doc query with
  | Ok text -> text
  | Error message ->
      failwithf "expected success for %S, got error: %s" query message ()

let run_error ?now ?tz doc query =
  match Oq.Eval.run_text ?now ?tz ~doc query with
  | Ok text -> failwithf "expected error for %S, got value: %s" query text ()
  | Error message -> message

let assert_contains text needle =
  if String.is_substring text ~substring:needle then ()
  else failwithf "expected %S to contain %S" text needle ()

let assert_not_contains text needle =
  if not (String.is_substring text ~substring:needle) then ()
  else failwithf "expected %S NOT to contain %S" text needle ()

let assert_exit outcome expected =
  let actual = Oq.Exit_code.to_int outcome.Oq.Cli.exit_code in
  let want = Oq.Exit_code.to_int expected in
  if actual <> want then
    failwithf "expected exit code %d, got %d (stderr: %s)" want actual
      (String.concat ~sep:" | " outcome.stderr_lines) ()

let require_stdout outcome =
  match outcome.Oq.Cli.stdout with
  | Some stdout -> stdout
  | None -> failwith "expected non-empty stdout"

let create_temp_dir () =
  let base = Option.value (Sys.getenv "TMPDIR") ~default:"/tmp" in
  let rec loop attempt =
    let path =
      Filename.concat base
        (sprintf "oq-audit-regressions-%d-%d" (Caml_unix.getpid ()) attempt)
    in
    if Stdlib.Sys.file_exists path then loop (attempt + 1)
    else (
      Caml_unix.mkdir path 0o755;
      path)
  in
  loop 0

let rec ensure_dir path =
  if String.equal path "" || String.equal path "." || String.equal path "/" then ()
  else if Stdlib.Sys.file_exists path then ()
  else (
    ensure_dir (Filename.dirname path);
    Caml_unix.mkdir path 0o755)

let write_file root relative_path content =
  let path = Filename.concat root relative_path in
  ensure_dir (Filename.dirname path);
  Out_channel.write_all path ~data:content;
  path

let rec remove_path path =
  match Caml_unix.lstat path with
  | exception Caml_unix.Unix_error (Caml_unix.ENOENT, _, _) -> ()
  | stats -> (
      match stats.st_kind with
      | Caml_unix.S_DIR ->
          Stdlib.Sys.readdir path
          |> Array.iter ~f:(fun name ->
                 if String.equal name "." || String.equal name ".." then ()
                 else remove_path (Filename.concat path name));
          Caml_unix.rmdir path
      | _ -> Caml_unix.unlink path)

let with_temp_dir f =
  let root = create_temp_dir () in
  Exn.protect ~f:(fun () -> f root) ~finally:(fun () -> remove_path root)

(* P0.1: Nested-list rendering (no uncaught Failure exception) *)
let () =
  let todo = parse_fixture "fixtures/corpus/todo_workflows.org" in
  let blocks = parse_fixture "fixtures/corpus/blocks_links_tables.org" in
  assert (
    String.equal
      (run_ok todo ".headings | map(.tags)")
      "[work, release]\n[work]\n[ops]");
  assert (
    String.equal (run_ok todo ".headings.tags")
      "[work, release]\n[work]\n[ops]");
  assert (String.equal (run_ok todo ".headings[0].tags") "work\nrelease");
  let mixed_tags =
    parse_inline "mixed-tags.org" "* First :a:b:\n* Second\n* Third :c:\n"
  in
  assert (
    String.equal
      (run_ok mixed_tags ".headings | map(.tags)")
      "[a, b]\n[]\n[c]");
  let rows = run_ok blocks ".tables[0].rows" in
  assert (
    String.equal rows
      "[Name, State]\n[-------+-------]\n[Build, OK]\n[Test, TODO]");
  let nested_rows = run_ok blocks ".tables | map(.rows)" in
  assert (
    String.equal nested_rows
      "[[Name, State], [-------+-------], [Build, OK], [Test, TODO]]")

(* P0.2: Piped document selectors respect upstream scope and reject invalid types *)
let () =
  let todo = parse_fixture "fixtures/corpus/todo_workflows.org" in
  let duplicate = parse_fixture "fixtures/corpus/duplicate_headings.org" in
  assert (String.equal (run_ok todo ".section('Submit weekly report') | .todos") "");
  assert (
    String.equal
      (run_ok todo ".section('Submit weekly report') | .done | map(.title)")
      "Submit weekly report");
  assert (
    String.equal
      (run_ok todo ".section('Prepare release') | .todos | map(.title)")
      "Prepare release");
  assert (
    String.equal
      (run_ok todo ".headings | filter(.title == 'DoesNotExist') | .tags")
      "");
  assert (String.equal (run_ok todo ".todos | .tags") "work\nrelease");
  assert (String.equal (run_ok todo ".done | .tags") "ops");
  assert (
    String.equal
      (run_ok duplicate ".section('Inbox', 9:13) | .headings | map(.title)")
      "Inbox\nFollow-up");
  assert (
    String.equal
      (run_ok duplicate ".section('Inbox', 6:8) | .headings | map(.title)")
      "Inbox");
  let multi =
    parse_inline "scoped.org"
      {|
* Alpha :alpha_tag:
:PROPERTIES:
:OWNER: Alice
:END:
** TODO Alpha task
SCHEDULED: <2026-02-20 Fri>
#+BEGIN_SRC ocaml
let a = 1
#+END_SRC
See https://alpha.example.com
| k | v |
| a | 1 |

* Beta :beta_tag:
:PROPERTIES:
:OWNER: Bob
:END:
** TODO Beta task
DEADLINE: <2026-02-21 Sat>
#+BEGIN_SRC python
b = 2
#+END_SRC
See https://beta.example.com
| k | v |
| b | 2 |
|}
  in
  assert (
    String.equal
      (run_ok multi ".section('Alpha') | .todos | map(.title)")
      "Alpha task");
  assert (String.equal (run_ok multi ".section('Alpha') | .tags") "alpha_tag");
  assert (
    String.equal
      (run_ok multi ".section('Alpha') | .property('OWNER') | map(.value)")
      "Alice");
  assert (
    String.equal
      (run_ok multi ".section('Alpha') | .code | map(.language)")
      "ocaml");
  assert (
    String.equal
      (run_ok multi ".section('Alpha') | .links | map(.target)")
      "https://alpha.example.com");
  assert (String.equal (run_ok multi ".section('Alpha') | .tables | .length") "1");
  assert (
    String.equal
      (run_ok multi ".section('Alpha') | .scheduled | map(.title)")
      "Alpha task");
  assert (String.equal (run_ok multi ".section('Alpha') | .deadline") "");
  assert (
    String.equal
      (run_ok multi ".section('Alpha') | .search('Beta task')")
      "");
  assert (
    String.equal
      (run_ok multi ".section('Beta') | .search('Beta task') | .length")
      "2");
  let err_str_list = run_error todo ".headings | map(.title) | .todos" in
  assert_contains err_str_list "cannot run after list containing string";
  assert_contains err_str_list "Hint:";
  let err_int = run_error todo ".headings | .length | .tags" in
  assert_contains err_int "cannot run after int";
  assert_contains err_int "Hint:";
  let err_link = run_error multi ".links | .todos" in
  assert_contains err_link "cannot run after list containing link";
  assert_contains err_link "Hint:"

(* P0.3: Directory-mode --limit, --max-bytes, --non-zero, and single-file miss handling *)
let () =
  with_temp_dir (fun root ->
      for i = 0 to 4 do
        let body =
          if i = 1 || i = 3 then "* Target\nneedle match here\n"
          else sprintf "* Other %d\nplain body\n" i
        in
        ignore (write_file root (sprintf "%02d.org" i) body)
      done;
      (* --limit caps groups with deterministic truncation metadata *)
      let limited =
        Oq.Cli.execute
          (Oq.Cli.make_request ~query:".headings | map(.title)" ~limit:2 root)
      in
      assert_exit limited Oq.Exit_code.Success;
      let stdout_limited = require_stdout limited in
      assert_contains stdout_limited "truncated=true";
      assert_contains stdout_limited "shown_groups=2";
      assert_contains stdout_limited "total_groups=5";
      assert_contains stdout_limited "00.org:";
      assert_contains stdout_limited "01.org:";
      assert_not_contains stdout_limited "02.org:";
      assert_contains
        (String.concat ~sep:"\n" limited.stderr_lines)
        "Warning: directory output truncated (shown 2/5 file groups; reason: --limit 2)";
      (* --max-bytes caps total rendered bytes deterministically *)
      let byte_capped =
        Oq.Cli.execute
          (Oq.Cli.make_request ~query:".headings | map(.title)" ~max_bytes:155
             root)
      in
      assert_exit byte_capped Oq.Exit_code.Success;
      let stdout_capped = require_stdout byte_capped in
      assert (String.length stdout_capped <= 155);
      assert_contains stdout_capped "truncated=true";
      assert_contains stdout_capped "total_groups=5";
      assert_contains
        (String.concat ~sep:"\n" byte_capped.stderr_lines)
        "--max-bytes 155";
      (* --non-zero suppresses 0 blocks *)
      let non_zero =
        Oq.Cli.execute
          (Oq.Cli.make_request ~query:".search('needle') | .length"
             ~non_zero:true root)
      in
      assert_exit non_zero Oq.Exit_code.Success;
      let stdout_nz = require_stdout non_zero in
      assert_contains stdout_nz "01.org:";
      assert_contains stdout_nz "03.org:";
      assert_not_contains stdout_nz "00.org:";
      assert_not_contains stdout_nz "02.org:";
      assert_not_contains stdout_nz "04.org:";
      (* Single-file .section miss does NOT abort directory scan *)
      let section_dir =
        Oq.Cli.execute
          (Oq.Cli.make_request ~query:".section('Target') | .text" root)
      in
      assert_exit section_dir Oq.Exit_code.Success;
      let stdout_sec = require_stdout section_dir in
      assert_contains stdout_sec "01.org:";
      assert_contains stdout_sec "03.org:";
      assert_not_contains stdout_sec "00.org:";
      (* Missing in all files succeeds with 0 groups *)
      let missing_all =
        Oq.Cli.execute
          (Oq.Cli.make_request ~query:".section('Nowhere')" root)
      in
      assert_exit missing_all Oq.Exit_code.Success;
      assert_not_contains (require_stdout missing_all) "00.org:";
      (* Single-file --max-bytes preserves valid UTF-8 boundaries *)
      let utf8_path =
        write_file root "utf8.org" "* Caf\xC3\xA9\n\xC3\xA9\xC3\xA9\xC3\xA9\xC3\xA9\n"
      in
      let utf8_out =
        Oq.Cli.execute
          (Oq.Cli.make_request ~query:".headings[0] | .text" ~max_bytes:10
             utf8_path)
      in
      assert_exit utf8_out Oq.Exit_code.Success;
      let utf8_stdout = require_stdout utf8_out in
      assert (String.length utf8_stdout <= 10);
      assert (Oq.Org.Utf8.is_valid utf8_stdout);
      assert_contains
        (String.concat ~sep:"\n" utf8_out.stderr_lines)
        "output truncated to --max-bytes 10")

(* P1.1: Upfront validation & Org.parse_file I/O vs parse error separation *)
let () =
  (* Invalid --now with NO query on missing path must exit 1 with empty stdout *)
  let bad_now =
    Oq.Cli.execute
      (Oq.Cli.make_request ~now:"not-a-date" "/tmp/oq-definitely-missing-path")
  in
  assert_exit bad_now Oq.Exit_code.Query_or_usage_error;
  assert (Option.is_none bad_now.stdout);
  assert_contains (String.concat ~sep:"\n" bad_now.stderr_lines) "invalid --now";
  (* Invalid --tz with NO query must exit 1 with empty stdout *)
  let bad_tz =
    Oq.Cli.execute
      (Oq.Cli.make_request ~tz:"Mars/Phobos"
         (resolve_test_path "fixtures/corpus"))
  in
  assert_exit bad_tz Oq.Exit_code.Query_or_usage_error;
  assert (Option.is_none bad_tz.stdout);
  assert_contains (String.concat ~sep:"\n" bad_tz.stderr_lines) "invalid --tz";
  (* Invalid query syntax on directory must exit 1 BEFORE scanning (stdout = None) *)
  let bad_query =
    Oq.Cli.execute
      (Oq.Cli.make_request ~query:".heading"
         (resolve_test_path "fixtures/corpus"))
  in
  assert_exit bad_query Oq.Exit_code.Query_or_usage_error;
  assert (Option.is_none bad_query.stdout);
  (* Invalid --limit and --max-bytes must exit 1 with empty stdout *)
  let bad_limit =
    Oq.Cli.execute
      (Oq.Cli.make_request ~limit:0 (resolve_test_path "fixtures/corpus"))
  in
  assert_exit bad_limit Oq.Exit_code.Query_or_usage_error;
  assert (Option.is_none bad_limit.stdout);
  let bad_max_bytes =
    Oq.Cli.execute
      (Oq.Cli.make_request ~max_bytes:(-5) (resolve_test_path "fixtures/corpus"))
  in
  assert_exit bad_max_bytes Oq.Exit_code.Query_or_usage_error;
  assert (Option.is_none bad_max_bytes.stdout);
  (* Org.parse_file separates Sys_error (Io_error) from Parse_error *)
  (match Oq.Org.parse_file "/tmp/oq-nonexistent-file-123456.org" with
  | Error (Oq.Org.Io_error _) -> ()
  | Error (Oq.Org.Parse_error _) ->
      failwith "expected Io_error, got Parse_error"
  | Ok _ -> failwith "expected Io_error, got Ok");
  with_temp_dir (fun root ->
      let bad_utf8 =
        write_file root "bad.org" (String.make 1 (Char.of_int_exn 0xFF))
      in
      match Oq.Org.parse_file bad_utf8 with
      | Error (Oq.Org.Parse_error { reason = Oq.Diagnostic.Invalid_utf8; _ }) ->
          ()
      | Error (Oq.Org.Io_error _) ->
          failwith "expected Parse_error Invalid_utf8, got Io_error"
      | Error (Oq.Org.Parse_error err) ->
          failwithf "expected Invalid_utf8, got %s"
            (Oq.Diagnostic.parse_reason_to_string err.reason) ()
      | Ok _ -> failwith "expected Parse_error, got Ok")

(* P1.2: Actionable unknown selector/field errors, span-miss candidates, no double Error: *)
let () =
  let todo = parse_fixture "fixtures/corpus/todo_workflows.org" in
  let err_sel = run_error todo ".heading" in
  assert_contains err_sel "did you mean .headings?";
  assert_contains err_sel "allowed:";
  assert_contains err_sel ".todos";
  let err_field = run_error todo ".todos | map(.deadline)" in
  assert_contains err_field "unknown field .deadline for heading";
  assert_contains err_field "allowed:";
  assert_contains err_field ".title";
  assert_not_contains err_field ".deadline,";
  let err_typo = run_error todo ".headings | map(.titl)" in
  assert_contains err_typo "did you mean .title?";
  assert_contains err_typo "allowed:";
  (* Directory mode ambiguity must NOT produce double "Error:" prefix *)
  let dir_ambig =
    Oq.Cli.execute
      (Oq.Cli.make_request ~query:".section('Inbox')"
         (resolve_test_path "fixtures/corpus"))
  in
  assert_exit dir_ambig Oq.Exit_code.Query_or_usage_error;
  let stderr = String.concat ~sep:"\n" dir_ambig.stderr_lines in
  assert_contains stderr "Error: query failed in duplicate_headings.org: ambiguous section title";
  assert_not_contains stderr "duplicate_headings.org: Error:"

(* P1.3: Unicode NFC path normalization, regex \/ unescaping & /-prefixed literals, file summary alignment *)
let () =
  (* Unicode NFC in Ordering.normalize_relative_path *)
  let nfd_cafe = "docs\\cafe\xCC\x81.org" in
  let nfc_cafe = "docs/caf\xC3\xA9.org" in
  assert (String.equal (Oq.Ordering.normalize_relative_path nfd_cafe) nfc_cafe);
  assert (
    Int.equal
      (Oq.Ordering.compare_result_ref
         { relative_path = nfd_cafe; start_line = 1; end_line = 2 }
         { relative_path = nfc_cafe; start_line = 1; end_line = 2 })
      0);
  (* Hangul Jamo NFD -> NFC *)
  let nfd_han = "\xE1\x84\x92\xE1\x85\xA1\xE1\x86\xAB.org" in
  let nfc_han = "\xED\x95\x9C.org" in
  assert (String.equal (Oq.Ordering.normalize_relative_path nfd_han) nfc_han);
  (* Combining class reordering + composition: a + acute(230) + dot-below(220) == a + dot-below + acute *)
  let nfd_reordered = "a\xCC\x81\xCC\xA3.org" in
  let nfc_expected = "\xE1\xBA\xA1\xCC\x81.org" in
  assert (
    String.equal
      (Oq.Ordering.normalize_relative_path nfd_reordered)
      nfc_expected);
  (* Regex \/ unescaping and /-prefixed literal searches *)
  let doc =
    parse_inline "paths.org"
      {|
* Config
Edit /etc/hosts and /usr/local/bin/tool.
Also check /foo and /foo/x literals.

* Release
Prepare release notes.

* Slash
Prepare/deploy pipeline and A/B test.
|}
  in
  (* Unclosed escaped slash MUST fail, NOT drop '/' and match 'Prepare release' *)
  assert_contains (run_error doc ".search('/Prepare\\/')") "malformed regex";
  assert_contains (run_error doc {|.search('/Prepare\/')|}) "malformed regex";
  (* Properly closed escaped slash regex matches 'Prepare/' ONLY *)
  assert (
    String.equal
      (run_ok doc {|.search('/Prepare\//') | map(.title)|})
      "Slash");
  assert (
    String.equal
      (run_ok doc ".search('/Prepare\\\\//') | map(.title)")
      "Slash");
  assert (
    String.equal
      (run_ok doc {|.search('/a\/b/i') | map(.title)|})
      "Slash");
  (* /-prefixed paths work directly as literal search *)
  assert (
    String.equal (run_ok doc ".search('/etc/hosts') | map(.title)") "Config");
  assert (
    String.equal
      (run_ok doc ".search('/usr/local/bin/tool') | map(.title)")
      "Config");
  (* Escaped leading slash works for ANY /-prefixed literal, including /foo and /foo/x *)
  assert (
    String.equal (run_ok doc {|.search('\/etc/hosts') | map(.title)|}) "Config");
  assert (
    String.equal (run_ok doc {|.search('\/foo') | map(.title)|}) "Config");
  assert (
    String.equal (run_ok doc {|.search('\/foo/x') | map(.title)|}) "Config");
  (* Existing invalid regex errors preserved *)
  assert_contains (run_error doc ".search('/foo/x')") "unsupported regex flags";
  assert_contains (run_error doc ".search('/foo')") "malformed regex";
  (* File summary todos/done alignment with .todos / .done *)
  let summary_out =
    Oq.Cli.execute
      (Oq.Cli.make_request
         (resolve_test_path "fixtures/corpus/todo_workflows.org"))
  in
  assert_exit summary_out Oq.Exit_code.Success;
  let summary_text = require_stdout summary_out in
  assert_contains summary_text "headings=3";
  assert_contains summary_text "todos=2";
  assert_contains summary_text "done=1";
  assert_contains summary_text "lines=14"
