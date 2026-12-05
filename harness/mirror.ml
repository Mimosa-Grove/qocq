(* Ports of the ten contract mirror cells, batched under one subcommand.
   Licence: AGPL-3.0-or-later.
   Why: the mirror cells assert the contract text and the probe shapes, and one
   native process reproduces their output byte for byte. *)

module H = Hutil
module Ho = Hosts

let cell_names =
  [ "marker-cells"; "init-shape-cell"; "init-rule-cells"; "declared-set-cells";
    "state-guard-cells"; "next-premise-cells"; "step-disjunct-cells";
    "nested-disjunction-cells"; "partial-assignment-cells";
    "duplicate-assignment-cells" ]

let die msg =
  prerr_endline msg;
  exit 1

let say emit fmt = Printf.ksprintf emit fmt

(* sh-quote: double quotes with backslash, quote, dollar and backtick
   escaped. *)
let sh_quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '"' -> Buffer.add_string b "\\\""
      | '$' -> Buffer.add_string b "\\$"
      | '`' -> Buffer.add_string b "\\`"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let pick args i key =
  match List.nth_opt args i with
  | Some v -> v
  | None -> (
      match Sys.getenv_opt key with Some v -> v | None -> die (key ^ " is not set"))

(* string/replace-all: every non-overlapping occurrence, left to right. *)
let replace_all pat repl s =
  let pl = String.length pat and n = String.length s in
  if pl = 0 then s
  else begin
    let b = Buffer.create n in
    let i = ref 0 in
    while !i < n do
      if !i + pl <= n && String.sub s !i pl = pat then begin
        Buffer.add_string b repl;
        i := !i + pl
      end
      else begin
        Buffer.add_char b s.[!i];
        incr i
      end
    done;
    Buffer.contents b
  end

(* string/split " " then drop empties then join: the normalised text. *)
let normalise t =
  let flat = replace_all "\n" " " t in
  H.join (List.filter (fun x -> x <> "") (H.split " " flat)) " "

let present flat phrase = H.find_opt phrase flat <> None

let file_has path phrase =
  Ho.exists path && H.find_opt phrase (H.read_file path) <> None

let file_lacks path phrase =
  Ho.exists path && H.find_opt phrase (H.read_file path) = None

(* find-all count: non-overlapping occurrences. *)
let count_occ pat s =
  let pl = String.length pat and n = String.length s in
  if pl = 0 then 0
  else begin
    let i = ref 0 and c = ref 0 in
    while !i + pl <= n do
      if String.sub s !i pl = pat then begin
        incr c;
        i := !i + pl
      end
      else incr i
    done;
    !c
  end

let vo_of v = String.sub v 0 (String.length v - 2) ^ ".vo"

let check_phrase emit prefix failures pr what phrase =
  if pr phrase then say emit "%s %s ok" prefix what
  else begin
    say emit "FAIL %s: missing %s" what phrase;
    incr failures
  end

let check_absent emit prefix failures pr what phrase =
  if pr phrase then begin
    say emit "FAIL %s: dead phrase survives: %s" what phrase;
    incr failures
  end
  else say emit "%s %s ok" prefix what

let finish_standard emit failures label marker =
  say emit "%s failures=%d" label !failures;
  emit (if !failures = 0 then "RESULT: pass" else "RESULT: fail");
  emit ("END-MARKER-" ^ marker);
  if !failures = 0 then 0 else 1

(* run a shell string after flushing the buffered report lines *)
let run_sh cmd =
  flush stdout;
  flush stderr;
  Ho.sh cmd

let run_capture cmd =
  flush stdout;
  flush stderr;
  Ho.sh_capture cmd

let typecheck_ok bin path =
  run_sh (bin ^ " typecheck " ^ sh_quote path ^ " 2>&1") = 0

let rocq_cmd () =
  if run_capture "command -v rocq" = "" then "opam exec --switch=qocq -- rocq"
  else "rocq"

(* marker-cells *)
let marker_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let corpus = pick args 1 "CORPUS_ROOT" in
  let failures = ref 0 in
  let census req_path =
    let log = "/tmp/qocq-markers-" ^ Ho.unique () ^ ".log" in
    let cmd =
      sh_quote Sys.executable_name ^ " census " ^ sh_quote corpus ^ " "
      ^ sh_quote req_path ^ " > " ^ sh_quote log ^ " 2>&1"
    in
    let rc = run_sh cmd in
    let sout = H.read_file log in
    Ho.rm log;
    (rc, sout)
  in
  let cells_of line =
    List.filter (fun x -> x <> "") (List.map H.trim (H.split "|" line))
  in
  let mutate_row text target repl =
    let b = Buffer.create (String.length text) in
    let done_ = ref false in
    List.iter
      (fun line ->
        let first = match cells_of line with x :: _ -> Some x | [] -> None in
        if (not !done_) && first = Some target then begin
          Buffer.add_string b repl;
          done_ := true
        end
        else Buffer.add_string b line;
        Buffer.add_char b '\n')
      (H.split "\n" text);
    if not !done_ then die "no row found to mutate";
    Buffer.contents b
  in
  let has_line sout pat = H.find_opt pat sout <> None in
  let clean_rc, clean_out = census req in
  if clean_rc <> 0 then begin
    say emit "FAIL clean census rc=%d" clean_rc;
    incr failures
  end;
  let def_line =
    "MARKER synthetic/identifier-edges.qnt def=2 val=3 run=0 valset=1"
  in
  if has_line clean_out def_line then say emit "MARKER-CELL def identifier-edges ok"
  else begin
    say emit "FAIL marker line missing: %s" def_line;
    incr failures
  end;
  let val_line = "MARKER real/janet-num/specs/impl-resolution.qnt def=0 val=7" in
  if has_line clean_out val_line then say emit "MARKER-CELL val impl-resolution ok"
  else begin
    say emit "FAIL marker line missing: %s" val_line;
    incr failures
  end;
  if has_line clean_out "DERIVE rows=75 diff=0 emit=6" then
    say emit "MARKER-CELL derive diff=0 emit=6 ok"
  else begin
    say emit "FAIL derivation line missing: DERIVE rows=75 diff=0 emit=6";
    incr failures
  end;
  let text = H.read_file req in
  let tmp = "/tmp/qocq-markers-" ^ Ho.unique () ^ ".md" in
  Ho.write_file tmp
    (mutate_row text "synthetic/identifier-edges.qnt"
       "| synthetic/identifier-edges.qnt | emit | - | 1 invariant, 1 observation |");
  let mut_rc, mut_out = census tmp in
  Ho.rm tmp;
  let mut_caught =
    mut_rc <> 0 && has_line mut_out "DIFF synthetic/identifier-edges.qnt"
  in
  say emit "MUTATION mutated=%s census_rc=%d caught=%s"
    "identifier-edges-row-emit" mut_rc (if mut_caught then "yes" else "no");
  if not mut_caught then begin
    say emit "FAIL the def-marker mutation was not caught";
    incr failures
  end;
  let ecdf_text = H.read_file req in
  let ecdf_tmp = "/tmp/qocq-markers-" ^ Ho.unique () ^ ".md" in
  Ho.write_file ecdf_tmp
    (mutate_row ecdf_text "real/janet-stats/specs/ecdf-ks.qnt"
       "| real/janet-stats/specs/ecdf-ks.qnt | emit | - | 5 |");
  let na_rc, na_out = census ecdf_tmp in
  Ho.rm ecdf_tmp;
  let na_caught =
    na_rc <> 0 && has_line na_out "DIFF real/janet-stats/specs/ecdf-ks.qnt"
  in
  say emit "MUTATION mutated=%s census_rc=%d caught=%s" "ecdf-ks-row-emit" na_rc
    (if na_caught then "yes" else "no");
  if not na_caught then begin
    say emit "FAIL the nested-any marker mutation was not caught";
    incr failures
  end;
  say emit "MARKER-CELLS failures=%d" !failures;
  emit "END-MARKER-MARKERS";
  if !failures = 0 then begin
    emit "RESULT: pass";
    0
  end
  else 1

(* init-shape-cell *)
let init_shape_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let corpus = pick args 1 "CORPUS_ROOT" in
  let pilot = pick args 2 "PILOT_DIR" in
  let text = H.read_file req in
  let lines = H.split "\n" text in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase = check_phrase emit "INIT-SHAPE" failures pr what phrase in
  check "5.4-definition" "defines `init_state` over the values the init action draws";
  check "5.4-pilot-shape" "two_phase_commit.v:76";
  check "5.4-constructor-quantified" "quantifies over the action's draws";
  check "5.4-constructor-conclusion" "Reachable (init_state <draws>)";
  check "5.4-multi-init-definition" "one parameterised `Definition` per init action";
  check "5.4-multi-init-name" "`init_state_<action>`";
  check "5.4-multi-init-lemma" "`<prop>_counterexample_<action>`";
  check "5.4-degeneration" "no quantifier appears where no draw exists";
  check "6.1-step2-quantified"
    "forall <draws>, <guards> -> ~ <prop> (init_state <draws>)";
  check "6.1-step2-every"
    "false at every initial state the init constructors produce";
  check "6.1-step2-partial" "some but not every initial state";
  check "6.1-step2-never-refutation" "never as a refutation";
  check "6.1-row-subject" "a property false at every initial state (step 2)";
  check "6.1-rowB-init"
    "`<inv>_init : forall <draws>, <guards> -> <inv> (init_state <draws>)`";
  check "D-16-every"
    "A property false at every initial state is emitted as a refutation";
  let singular = ref 0 in
  List.iter
    (fun l ->
      if H.find_opt "at the initial state" l <> None then begin
        say emit "FAIL singular phrasing survives: %s" l;
        incr singular;
        incr failures
      end)
    lines;
  say emit "INIT-SHAPE singular-phrasing lines=%d" !singular;
  check "5.1-init-row"
    "a disjunctive body, `any { ... }` or a top-level disjunction, matches no row";
  check "5.1-at-least-one" "at least one init action";
  check "5.4-no-machine" "refused by `R-NO-MACHINE`";
  check "9.3-four-conditions" "Four subset conditions";
  let tpc = pilot ^ "/two_phase_commit.v" in
  let ib = pilot ^ "/invariant_basics.v" in
  if file_has tpc "Definition init_state (rms : list RM) : State" then
    say emit "INIT-SHAPE pilot-parameterised ok"
  else begin
    say emit "FAIL pilot-parameterised: %s lacks the parameterised init_state" tpc;
    incr failures
  end;
  if file_has tpc "Lemma inv_init : forall rms, Inv rms (init_state rms)." then
    say emit "INIT-SHAPE pilot-quantified-init-lemma ok"
  else begin
    say emit "FAIL pilot-quantified-init-lemma: %s lacks the quantified lemma" tpc;
    incr failures
  end;
  if
    file_has ib "Definition init_state : State :="
    && file_has ib "Lemma capacityNonNegative_init : capacityNonNegative init_state."
  then say emit "INIT-SHAPE pilot-closed ok"
  else begin
    say emit "FAIL pilot-closed: %s lacks the closed init state or its init lemma" ib;
    incr failures
  end;
  let solver = corpus ^ "/real/janet-stats/specs/iterative-solver.qnt" in
  if file_has solver "nondet ms = Set(1, 2).oneOf();" then
    say emit "INIT-SHAPE corpus-drawing-init ok"
  else begin
    say emit "FAIL corpus-drawing-init: %s lacks the init draw" solver;
    incr failures
  end;
  finish_standard emit failures "INIT-SHAPE" "INIT-SHAPE"

(* init-rule-cells *)
let init_rule_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let corpus = pick args 1 "CORPUS_ROOT" in
  let pilot = pick args 2 "PILOT_DIR" in
  let text = H.read_file req in
  let lines = H.split "\n" text in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase = check_phrase emit "INIT-RULE" failures pr what phrase in
  check "5.1-name-rule"
    "An init action is the action declaration named `init`, the form the `action init` row gives";
  check "5.1-census-agreement"
    "section 9.3's census marker counts init presence as this declaration's presence";
  check "5.1-at-most-one"
    "A module carries at most one init action, because Quint rejects a second declaration named `init` (QNT101)";
  check "5.1-row-tie" "holds exactly when the file declares `action init`";
  check "5.4-union-scope"
    "No admitted module reaches the union: under section 5.1's definition the machine carries at most one init constructor (Quint rejects a second declaration named `init`, QNT101), so an admitted module writes the singular `init_state` and `<prop>_counterexample`";
  check "5.4-dependency-set"
    "the drawn values of the init action's `nondet` bindings, whether or not an assignment mentions a draw; these are the only values the definition is parameterised over (the `module` row's form carries no parameter list, `const` and `assume` are refused, `pure val` and `pure def` are inlined at use, and the toolchain parses no parameterised module header, QNT000), the parameterised shape `two_phase_commit.v:76` writes for `rms`";
  let dead = ref 0 in
  List.iter
    (fun l ->
      if H.find_opt "module's own parameters" l <> None then begin
        say emit "FAIL dead dependency source survives: %s" l;
        incr dead;
        incr failures
      end)
    lines;
  say emit "INIT-RULE dead-source lines=%d" !dead;
  check "6.5-counterexample-included"
    "for every shape-A, shape-B, observation and refutation theorem, the refutation shape's counterexample lemma included (it is a generated artefact of the proved file, section 6.1)";
  let census_script = "harness/census.ml" in
  if file_has census_script "init = act \"init\"" then
    say emit "INIT-RULE census-name-marker ok"
  else begin
    say emit "FAIL census-name-marker: %s does not carry the name-based init marker"
      census_script;
    incr failures
  end;
  let drive = corpus ^ "/synthetic/observation-drive.qnt" in
  if file_has drive "action reset = all {" then
    say emit "INIT-RULE corpus-shape-counterexample ok"
  else begin
    say emit
      "FAIL corpus-shape-counterexample: %s lacks the constant-assignment reset action"
      drive;
    incr failures
  end;
  let tpc = pilot ^ "/two_phase_commit.v" in
  let ib = pilot ^ "/invariant_basics.v" in
  if file_has tpc "Membership in rms is the `nondet rm =" then
    say emit "INIT-RULE pilot-drawn-parameter ok"
  else begin
    say emit "FAIL pilot-drawn-parameter: %s does not tie rms to the draw" tpc;
    incr failures
  end;
  if file_has ib "Lemma queueWithinCapacity_counterexample :" then
    say emit "INIT-RULE pilot-counterexample-lemma ok"
  else begin
    say emit "FAIL pilot-counterexample-lemma: %s lacks the proved counterexample lemma"
      ib;
    incr failures
  end;
  finish_standard emit failures "INIT-RULE" "INIT-RULE"

(* declared-set-cells *)
let declared_set_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let corpus = pick args 1 "CORPUS_ROOT" in
  let pilot = pick args 2 "PILOT_DIR" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase =
    check_phrase emit "DECLARED-SET" failures pr what phrase
  in
  let check_absent what phrase =
    check_absent emit "DECLARED-SET" failures pr what phrase
  in
  check "5.2-case4-declared"
    "a declared `Set[E]` type where `E` is an accepted type other than a record, an integer or a set";
  check "5.2-case4-literal"
    "A `nondet` draw's set literal (section 5.1) is a finite enumeration, not a declared `Set` type.";
  check "5.2-refusal-scoped"
    "elements of a declared `Set` type that are records, integers, or sets";
  check "5.5-setelem-trigger"
    "a declared `Set[E]` type whose element type is a record, an integer, or a set";
  check "9.3-marker-declared"
    "The `Set[...]` element forms of this paragraph are declared types; a `nondet` draw's literal set is a finite enumeration and is not a table claim";
  check "6.1-step2-condition"
    "The refutation shape is selected only when both the counterexample lemma and `<prop>_refuted : exists s, ~ <prop> s` close";
  check "6.1-step2-continue"
    "if the counterexample lemma closes but the refuted lemma does not, the property continues at step 3 (shape A, shape B, obligation)";
  check "6.1-row-condition"
    "selected only when both the counterexample lemma and the refuted lemma close";
  check "6.1-prose-condition"
    "The shape is selected only when both the counterexample lemma and `<prop>_refuted : exists s, ~ <prop> s` close";
  check "D-16-condition"
    "and the shape is selected only when both the counterexample lemma and `<prop>_refuted : exists s, ~ <prop> s` close; if the counterexample lemma closes but the refuted lemma does not, the property continues at step 3 (shape A, shape B, obligation)";
  check "D-18-selection"
    "each step is a kernel fact, the refutation shape's selection condition included (D-16)";
  check "5.4-draws" "defines `init_state` over the values the init action draws";
  check "5.4-unused-draw"
    "whether or not an assignment mentions a draw; these are the only values the definition is parameterised over";
  check "5.4-inlined" "`pure val` and `pure def` are inlined at use";
  check_absent "dead-type-trigger"
    "a set whose element type is a record, an integer, or a set";
  check_absent "dead-dependency-head"
    "the values the initial state depends on";
  check_absent "dead-dependency-source"
    "the only dependency source an admitted module has";
  check_absent "dead-unconditional-refutation"
    "and the shape is a refutation";
  let census_script = "harness/census.ml" in
  if file_has census_script "H.contains \"Set[int]\" text" then
    say emit "DECLARED-SET census-declared-marker ok"
  else begin
    say emit
      "FAIL census-declared-marker: %s does not carry the declared-form setelem marker"
      census_script;
    incr failures
  end;
  let solver = corpus ^ "/real/janet-stats/specs/iterative-solver.qnt" in
  if file_has solver "nondet ms = Set(1, 2).oneOf();" then
    say emit "DECLARED-SET corpus-literal-draw ok"
  else begin
    say emit "FAIL corpus-literal-draw: %s lacks the literal draw" solver;
    incr failures
  end;
  let ib = pilot ^ "/invariant_basics.v" in
  if file_has ib "Lemma queueWithinCapacity_counterexample :" then
    say emit "DECLARED-SET pilot-counterexample ok"
  else begin
    say emit "FAIL pilot-counterexample: %s lacks the counterexample lemma" ib;
    incr failures
  end;
  if file_has ib "Lemma queueWithinCapacity_refuted :" then
    say emit "DECLARED-SET pilot-refuted ok"
  else begin
    say emit "FAIL pilot-refuted: %s lacks the refuted lemma" ib;
    incr failures
  end;
  let tmp = "/tmp/qocq-f16-" ^ Ho.unique () in
  Ho.mkdir tmp;
  let spit name body =
    let path = tmp ^ "/" ^ name in
    Ho.write_file path body;
    path
  in
  let empty_draw =
    spit "emptydraw.qnt"
      (String.concat ""
         [ "module EmptyInit {\n";
           "  var x: int\n\n";
           "  action init =\n";
           "    nondet v = Set().oneOf();\n";
           "    all { x' = v }\n\n";
           "  action step = all { x' = x }\n\n";
           "  invariant trueInv = 1 == 1\n";
           "}\n" ])
  in
  let empty_declared =
    spit "emptydeclared.qnt"
      (String.concat ""
         [ "module EmptyDeclared {\n";
           "  var x: int\n\n";
           "  pure val S = Set()\n\n";
           "  action init =\n";
           "    nondet v = S.oneOf();\n";
           "    all { x' = v }\n\n";
           "  action step = all { x' = x }\n\n";
           "  invariant trueInv = 1 == 1\n";
           "}\n" ])
  in
  let false_guard =
    spit "falseguard.qnt"
      (String.concat ""
         [ "module FalseGuard {\n";
           "  var x: int\n\n";
           "  action init = all { x' = 0, 1 == 2 }\n\n";
           "  action step = all { x' = x }\n\n";
           "  invariant trueInv = 1 == 1\n";
           "}\n" ])
  in
  List.iter
    (fun (name, path) ->
      if typecheck_ok "quint" path then say emit "DECLARED-SET typecheck-%s ok" name
      else begin
        say emit "FAIL typecheck-%s: %s does not typecheck" name path;
        incr failures
      end)
    [ ("emptydraw", empty_draw); ("emptydeclared", empty_declared);
      ("falseguard", false_guard) ];
  let witness_v =
    spit "witness_probe.v"
      (String.concat ""
         [ "(* Probe: the two kernel facts the refutation shape's\n";
           "   witness condition reads. Licence: AGPL-3.0-or-later. *)\n";
           "Require Import ZArith Lia List.\n";
           "Import ListNotations.\n";
           "Open Scope Z_scope.\n\n";
           "Record State := { x : Z }.\n\n";
           "Definition prop (s : State) : Prop := 1 = 1.\n\n";
           "Definition init_state (v : Z) : State := {| x := v |}.\n\n";
           "(* The init check closes vacuously over the empty draw. *)\n";
           "Lemma counterexample :\n";
           "  forall v, In v ([] : list Z) -> ~ prop (init_state v).\n";
           "Proof.\n";
           "  intros v H. inversion H.\n";
           "Qed.\n\n";
           "(* The refuted lemma does not close: its negation proves. *)\n";
           "Lemma refuted_does_not_close :\n";
           "  ~ (exists s : State, ~ prop s).\n";
           "Proof.\n";
           "  intros [s H]. apply H. reflexivity.\n";
           "Qed.\n" ])
  in
  let cmd = rocq_cmd () in
  let rocq_out = run_capture (cmd ^ " compile " ^ sh_quote witness_v ^ " 2>&1") in
  let vo_path = vo_of witness_v in
  if Ho.exists vo_path && H.find_opt "counterexample" (H.read_file witness_v) <> None
  then say emit "DECLARED-SET rocq-witness-probe ok (%s)" vo_path
  else begin
    say emit "FAIL rocq-witness-probe: compile output %s" rocq_out;
    incr failures
  end;
  say emit "DECLARED-SET fixtures=%s" tmp;
  finish_standard emit failures "DECLARED-SET" "DECLARED-SET"

(* state-guard-cells *)
let state_guard_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let _corpus = pick args 1 "CORPUS_ROOT" in
  let _pilot = pick args 2 "PILOT_DIR" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase = check_phrase emit "STATE-GUARD" failures pr what phrase in
  let check_absent what phrase =
    check_absent emit "STATE-GUARD" failures pr what phrase
  in
  check "5.1-definition"
    "the term `state guards` names the membership conditions the action's `nondet` bindings carry";
  check "5.1-written-conjunct"
    "The condition is the binding's own set or a conjunct the body writes";
  check "5.1-refusal"
    "A boolean conjunct in an init body that is not an assignment, not a `nondet` binding and not a membership condition matches no row";
  check "5.1-subject"
    "`test/refusals/non-membership-guard.qnt` is the subject section 9.3 names for the shape";
  check "5.1-non-init-scope" "The non-init row's use of the term is unchanged";
  check "5.5-construct-row"
    "an init body carrying a boolean conjunct that is not an assignment, not a `nondet` binding and not a membership condition (section 5.1)";
  check_absent "5.5-old-row-tail"
    "under the definition in section 5.1, and a plain `def` declaration";
  check "9.3-fixture-subject"
    "The non-membership conjunct refusal of section 5.1 has its own subject, `test/refusals/non-membership-guard.qnt`";
  check "5.4-membership-guard"
    "guards each with the membership conditions the draw carries (section 5.1): its membership in the drawn set and every membership conjunct the body writes";
  check "5.4-narrowing-conjunct"
    "every membership conjunct the body writes, each emitted as `In <draw> <set>` over a `list`";
  check "6.1-membership-guard"
    "the draws and guards being the init action's `nondet` bindings and the membership conditions the draws carry (section 5.4): their membership in the drawn sets and every membership conjunct the body writes";
  check "D-19-totality" "`R-CONSTRUCT` refuses a form no row admits";
  check "AC-7-subject" "Every refusal code has a subject";
  let repo_root = "." in
  let fixture = repo_root ^ "/test/refusals/non-membership-guard.qnt" in
  if not (Ho.exists fixture) then begin
    say emit "FAIL fixture: %s is missing" fixture;
    incr failures
  end
  else
    List.iter
      (fun (what, phrase) ->
        if file_has fixture phrase then say emit "STATE-GUARD %s ok" what
        else begin
          say emit "FAIL %s: %s lacks %s" what fixture phrase;
          incr failures
        end)
      [ ("fixture-init", "action init = all {");
        ("fixture-guard", "1 == 2");
        ("fixture-step", "action step = any {") ];
  let tmp = "/tmp/qocq-f17-" ^ Ho.unique () in
  Ho.mkdir tmp;
  let spit name body =
    let path = tmp ^ "/" ^ name in
    Ho.write_file path body;
    path
  in
  let membership_only =
    spit "membershiponly.qnt"
      (String.concat ""
         [ "module MembershipOnly {\n";
           "  var x: int\n\n";
           "  action init =\n";
           "    nondet v = Set(1, 2).oneOf();\n";
           "    all { x' = v }\n\n";
           "  action tick = all { x' = x }\n";
           "  action step = any { tick }\n";
           "}\n" ])
  in
  let written_membership =
    spit "writtenmembership.qnt"
      (String.concat ""
         [ "module WrittenMembership {\n";
           "  var x: int\n\n";
           "  action init =\n";
           "    nondet v = Set(1, 2).oneOf();\n";
           "    all { x' = v, v.in(Set(1, 2)) }\n\n";
           "  action tick = all { x' = x }\n";
           "  action step = any { tick }\n";
           "}\n" ])
  in
  let narrowing_membership =
    spit "narrowingmembership.qnt"
      (String.concat ""
         [ "module NarrowingMembership {\n";
           "  var x: int\n\n";
           "  action init =\n";
           "    nondet v = Set(1, 2, 3).oneOf();\n";
           "    all { x' = v, v.in(Set(1, 2)) }\n\n";
           "  action tick = all { x' = x }\n";
           "  action step = any { tick }\n";
           "}\n" ])
  in
  List.iter
    (fun (name, path) ->
      if typecheck_ok "quint" path then say emit "STATE-GUARD typecheck-%s ok" name
      else begin
        say emit "FAIL typecheck-%s: %s does not typecheck" name path;
        incr failures
      end)
    [ ("fixture-refused-shape", fixture); ("membership-only", membership_only);
      ("written-membership", written_membership);
      ("narrowing-membership", narrowing_membership) ];
  say emit "STATE-GUARD fixtures=%s" tmp;
  finish_standard emit failures "STATE-GUARD" "STATE-GUARD"

(* next-premise-cells *)
let next_premise_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let pilot = pick args 1 "PILOT_DIR" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase =
    check_phrase emit "NEXT-PREMISE" failures pr what phrase
  in
  let check_file what path phrase =
    if file_has path phrase then say emit "NEXT-PREMISE %s ok" what
    else begin
      say emit "FAIL %s: %s lacks %s" what path phrase;
      incr failures
    end
  in
  let check_file_absent what path phrase =
    if file_lacks path phrase then say emit "NEXT-PREMISE %s ok" what
    else begin
      say emit "FAIL %s: %s carries %s" what path phrase;
      incr failures
    end
  in
  check "5.4-subject"
    "one `Definition` per action the step action disjoins, other than the init action, the step action and a dropped stutter action";
  check "5.4-next-subject"
    "one constructor per action the step action disjoins, other than a dropped stutter action, in `Inductive Next : State -> State -> Prop`";
  check "5.4-premise-vector"
    "the constructor premising the action's state guards and taking its `nondet` draws as parameters with their membership premises";
  let ib = pilot ^ "/invariant_basics.v" in
  let tpc = pilot ^ "/two_phase_commit.v" in
  check_file "ib-def-enqueue" ib "Definition enqueue (s : State)";
  check_file "ib-def-serve" ib "Definition serve (s : State)";
  check_file "ib-def-rebalance" ib "Definition rebalance (s : State)";
  check_file_absent "ib-no-def-init" ib "Definition init ";
  check_file_absent "ib-no-def-step" ib "Definition step ";
  check_file_absent "ib-no-next-init" ib "Next_init";
  check_file_absent "ib-no-next-step" ib "Next_step";
  check_file_absent "tpc-no-def-init" tpc "Definition init ";
  check_file_absent "tpc-no-def-step" tpc "Definition step ";
  check_file_absent "tpc-no-next-init" tpc "Next_init";
  check_file_absent "tpc-no-next-step" tpc "Next_step";
  check_file "ib-own-reading" ib "one constructor per action";
  check_file "tpc-prepare-params" tpc "Next_prepare : forall s r,";
  check_file "tpc-prepare-premises" tpc
    "In r rms -> statuses s r = Working -> Next rms s (do_prepare s r)";
  check_file "tpc-abort-membership" tpc "In r rms ->";
  finish_standard emit failures "NEXT-PREMISE" "NEXT-PREMISE"

(* step-disjunct-cells *)
let step_disjunct_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase =
    check_phrase emit "STEP-DISJUNCT" failures pr what phrase
  in
  let check_absent what phrase =
    check_absent emit "STEP-DISJUNCT" failures pr what phrase
  in
  check "5.4-subject-disjunct"
    "one `Definition` per action the step action disjoins, other than the init action, the step action and a dropped stutter action, the init action's `Definition` being `init_state`";
  check "5.4-next-subject-disjunct"
    "one constructor per action the step action disjoins, other than a dropped stutter action, in `Inductive Next : State -> State -> Prop`";
  check "5.4-init-constructor"
    "the init action's constructor concluding `Next <pre-state> (init_state <draws>)` where the step action disjoins it";
  check "5.4-exclusion"
    "An action the step action does not disjoin is not part of the transition relation: it contributes no `Definition` and no `Next` constructor";
  check_absent "5.4-dead-subject"
    "one `Definition` per action other than the init action";
  check_absent "5.4-dead-next-subject" "one constructor per such action";
  let tmp = "/tmp/qocq-f19-" ^ Ho.unique () in
  Ho.mkdir tmp;
  let spit name body =
    let path = tmp ^ "/" ^ name in
    Ho.write_file path body;
    path
  in
  let stray_qnt =
    spit "stray.qnt"
      (String.concat ""
         [ "module Stray {\n";
           "  var x: int\n\n";
           "  action init = all { x' = 0 }\n";
           "  action bump = all { x' = x + 1 }\n";
           "  action stray = all { x' = -100 }\n";
           "  action step = any { bump }\n\n";
           "  val nonNegative = x >= 0\n";
           "}\n" ])
  in
  let stepinit_qnt =
    spit "stepinit.qnt"
      (String.concat ""
         [ "module StepInit {\n";
           "  var x: int\n\n";
           "  action init = all { x' = 0 }\n";
           "  action bump = all { x' = x + 1 }\n";
           "  action step = any { init, bump }\n\n";
           "  val nonNegative = x >= 0\n";
           "}\n" ])
  in
  List.iter
    (fun (name, path) ->
      if typecheck_ok "quint" path then say emit "STEP-DISJUNCT typecheck-%s ok" name
      else begin
        say emit "FAIL typecheck-%s: %s does not typecheck" name path;
        incr failures
      end)
    [ ("stray", stray_qnt); ("stepinit", stepinit_qnt) ];
  let machine_v =
    spit "stray_machine.v"
      (String.concat ""
         [ "(* Machine probe for the step-disjunct subject: ";
           "a machine whose `Next` carries a ";
           "constructor for an action the step action does not ";
           "disjoin reaches a state the specification's ";
           "step-only relation cannot. The machine `Next` ";
           "carries the stray constructor; `SpecReach` is the ";
           "step-only relation. Licence: AGPL-3.0-or-later. *)\n";
           "From Stdlib Require Import ZArith Lia.\n";
           "Open Scope Z_scope.\n\n";
           "Record State : Type := mkState { x : Z }.\n\n";
           "Definition init_state : State := mkState 0.\n";
           "Definition bump (s : State) : State := mkState (x s + 1).\n";
           "Definition stray (s : State) : State := mkState (-100).\n\n";
           "Inductive Next : State -> State -> Prop :=\n";
           "| Next_bump : forall s, Next s (bump s)\n";
           "| Next_stray : forall s, Next s (stray s).\n\n";
           "Inductive Reachable : State -> Prop :=\n";
           "| Reachable_init : Reachable init_state\n";
           "| Reachable_step : forall s s', Reachable s -> Next s s' -> Reachable s'.\n\n";
           "Definition obs (s : State) : Prop := x s = -100.\n\n";
           "Lemma machine_observation : exists s, Reachable s /\\ obs s.\n";
           "Proof.\n";
           "  exists (stray init_state).\n";
           "  split.\n";
           "  - apply Reachable_step with (s := init_state).\n";
           "    + apply Reachable_init.\n";
           "    + apply Next_stray.\n";
           "  - unfold stray, init_state. reflexivity.\n";
           "Qed.\n\n";
           "Definition NextBump (s s' : State) : Prop := s' = bump s.\n\n";
           "Inductive SpecReach : State -> Prop :=\n";
           "| SInit : SpecReach init_state\n";
           "| SStep : forall s s', SpecReach s -> NextBump s s' -> SpecReach s'.\n\n";
           "Lemma spec_nonneg : forall s, SpecReach s -> 0 <= x s.\n";
           "Proof.\n";
           "  intros s R. induction R as [|s s' R IH H].\n";
           "  - unfold init_state. simpl. lia.\n";
           "  - unfold NextBump in H. subst s'. simpl. lia.\n";
           "Qed.\n\n";
           "Lemma spec_no_stray : ~ SpecReach (stray init_state).\n";
           "Proof.\n";
           "  intro H. pose proof (spec_nonneg _ H). simpl in H0. lia.\n";
           "Qed.\n\n";
           "Print Assumptions machine_observation.\n";
           "Print Assumptions spec_no_stray.\n" ])
  in
  List.iter
    (fun (what, phrase) ->
      if file_has machine_v phrase then say emit "STEP-DISJUNCT %s ok" what
      else begin
        say emit "FAIL %s: %s lacks %s" what machine_v phrase;
        incr failures
      end)
    [ ("machine-fact-observation",
       "Lemma machine_observation : exists s, Reachable s /\\ obs s.");
      ("machine-fact-no-stray",
       "Lemma spec_no_stray : ~ SpecReach (stray init_state).") ];
  let cmd = rocq_cmd () in
  let rocq_out = run_capture (cmd ^ " compile " ^ sh_quote machine_v ^ " 2>&1") in
  let vo_path = vo_of machine_v in
  let closings = count_occ "Closed under the global context" rocq_out in
  if Ho.exists vo_path && closings = 2 then
    say emit "STEP-DISJUNCT machine-facts ok (%s, %d closed)" vo_path closings
  else begin
    say emit "FAIL machine-facts: compile output %s (closed=%d)" rocq_out closings;
    incr failures
  end;
  say emit "STEP-DISJUNCT fixtures=%s" tmp;
  finish_standard emit failures "STEP-DISJUNCT" "STEP-DISJUNCT"

(* repo-root relative fixture path, the binary runs from the repository root *)
let repo_path rel = "./" ^ rel

let census_pin emit prefix failures repo_root =
  let census_rel = "harness/census.ml" in
  let census_path = repo_root ^ "/" ^ census_rel in
  let manifest = Jdn.parse_file (repo_root ^ "/instruments.jdn") in
  let stated = ref "" in
  List.iter
    (fun e ->
      if Jdn.get_str e "path" = census_rel then
        stated := Jdn.get_str e "sha256")
    (Jdn.get_list manifest "instruments");
  let measured_out =
    H.trim (run_capture ("sha256sum " ^ sh_quote census_path))
  in
  let measured = match H.split " " measured_out with x :: _ -> x | [] -> "" in
  if String.length !stated = 64 && !stated = measured then
    say emit "%s census-pin ok (%s)" prefix measured
  else begin
    say emit "FAIL census-pin: stated=%s measured=%s" !stated measured;
    incr failures
  end

(* nested-disjunction-cells *)
let nested_disjunction_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase =
    check_phrase emit "NESTED-DISJUNCTION" failures pr what phrase
  in
  let check_absent what phrase =
    check_absent emit "NESTED-DISJUNCTION" failures pr what phrase
  in
  check "5.1-row-exclusion"
    "a boolean disjunct inside the body's `all { ... }` block is not an assignment, a state guard or a `nondet` binding, so a body carrying one matches no row";
  check "5.1-paragraph-subject"
    "and `test/refusals/nested-disjunction.qnt` is the subject section 9.3 names for the shape";
  check "5.1-paragraph-rationale"
    "a disjunctive group's post-state is not a function of the pre-state, so section 5.4 states no constructor shape for the body";
  check "5.5-rank14-shape"
    "a non-init action body carrying a boolean disjunct inside its `all { ... }` block (section 5.1)";
  check "9.3-row-refusal"
    "| real/janet-stats/specs/ecdf-ks.qnt | refuse | R-CONSTRUCT | nested disjunctive group in action body; any=1 |";
  check "9.3-caption-counts" "Table caption. Counts: `emit` 6, `refuse` 69.";
  check "9.3-caption-construct" "`R-CONSTRUCT` 2, `R-COMPANION-MISSING` 0";
  check "9.3-marker-carried"
    "The action-body shape conditions of section 5.1 are marker-carried where the table decides them";
  check "9.3-fixture-paragraph"
    "The nested-disjunction refusal of section 5.1 has its own subject";
  check "1-precision-wording"
    "less the dropped stutter self-loops, whose removal leaves the reachable state set unchanged";
  check "oq-consequence-three" "the three `emit` rows that carry a `val inv` bundle";
  check_absent "9.3-dead-row"
    "| real/janet-stats/specs/ecdf-ks.qnt | emit | - | 5 |";
  check_absent "9.3-dead-conjunctions"
    "every `emit` row's action bodies are conjunctions";
  check_absent "9.3-dead-five-conditions" "Five subset conditions";
  check_absent "dead-four-emit-rows"
    "the four `emit` rows that carry a `val inv` bundle";
  check_absent "1-dead-identity"
    "the same transition relation that Apalache checks at a step bound is proved";
  check_absent "dead-shape-a-example" "`dBounded` and `dSymmetric` in `ecdf-ks`";
  check_absent "dead-nullary-list"
    "(`impl-resolution`, `ecdf-ks`, `iterative-solver`";
  let repo_root = "." in
  let fixture_rel = "test/refusals/nested-disjunction.qnt" in
  let fixture_path = repo_root ^ "/" ^ fixture_rel in
  let fixture_stat = Ho.exists fixture_path in
  if not fixture_stat then begin
    say emit "FAIL fixture-existence: %s is missing" fixture_rel;
    incr failures
  end
  else begin
    say emit "NESTED-DISJUNCTION fixture-existence ok";
    let body = H.read_file fixture_path in
    if
      H.find_opt "any {" body <> None
      && H.find_opt "= all {" body <> None
      && H.find_opt "action init = any {" body = None
    then say emit "NESTED-DISJUNCTION fixture-shape ok"
    else begin
      say emit "FAIL fixture-shape: %s does not carry the nested disjunctive shape"
        fixture_rel;
      incr failures
    end
  end;
  if fixture_stat && typecheck_ok "quint" fixture_path then
    say emit "NESTED-DISJUNCTION fixture-typecheck ok"
  else begin
    say emit "FAIL fixture-typecheck: %s does not typecheck" fixture_rel;
    incr failures
  end;
  census_pin emit "NESTED-DISJUNCTION" failures repo_root;
  finish_standard emit failures "NESTED-DISJUNCTION" "NESTED-DISJUNCTION"

(* partial-assignment-cells *)
let partial_assignment_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase =
    check_phrase emit "PARTIAL-ASSIGNMENT" failures pr what phrase
  in
  let check_absent what phrase =
    check_absent emit "PARTIAL-ASSIGNMENT" failures pr what phrase
  in
  check "5.1-row-clause"
    "a non-init action: a conjunction of assignments, state guards and `nondet` bindings, each assigns every variable";
  check "5.1-paragraph-subject"
    "A non-init action body that does not assign every variable matches no row";
  check "5.1-paragraph-rationale"
    "section 5.4 states one `Definition` per step-disjunct action and no next-state construction for a variable the action leaves unassigned";
  check "5.1-paragraph-siblings"
    "A body that assigns no variable, and a body of state guards and `nondet` bindings alone, are the same class";
  check "5.1-paragraph-duplicate"
    "Quint refuses it at typecheck (`QNT202`, multiple updates of one variable)";
  check "5.1-paragraph-fixture"
    "`test/refusals/partial-assignment.qnt` is the subject section 9.3 names for the shape";
  check "5.5-rank14-shape"
    "a non-init action body that does not assign every variable (section 5.1)";
  check "9.3-fixture-paragraph"
    "The partial-assignment refusal of section 5.1 has its own subject";
  check "9.3-caption-counts" "Table caption. Counts: `emit` 6, `refuse` 69.";
  check "9.3-caption-construct" "`R-CONSTRUCT` 2, `R-COMPANION-MISSING` 0";
  check_absent "5.1-dead-row"
    "a non-init action: a conjunction of assignments, state guards and `nondet` bindings; a boolean disjunct";
  let repo_root = "." in
  let fixture_rel = "test/refusals/partial-assignment.qnt" in
  let fixture_path = repo_root ^ "/" ^ fixture_rel in
  let fixture_stat = Ho.exists fixture_path in
  if not fixture_stat then begin
    say emit "FAIL fixture-existence: %s is missing" fixture_rel;
    incr failures
  end
  else begin
    say emit "PARTIAL-ASSIGNMENT fixture-existence ok";
    let body = H.read_file fixture_path in
    if
      H.find_opt "var y: int" body <> None
      && H.find_opt "action init = all { x' = 0, y' = 0 }" body <> None
      && H.find_opt "action inc = all { x' = x + 1 }" body <> None
    then say emit "PARTIAL-ASSIGNMENT fixture-shape ok"
    else begin
      say emit "FAIL fixture-shape: %s does not carry the partial-assignment shape"
        fixture_rel;
      incr failures
    end
  end;
  if fixture_stat then
    List.iter
      (fun bin ->
        if typecheck_ok bin fixture_path then
          say emit "PARTIAL-ASSIGNMENT fixture-typecheck %s ok" bin
        else begin
          say emit "FAIL fixture-typecheck: %s does not typecheck under %s"
            fixture_rel bin;
          incr failures
        end)
      [ "quint"; "quint-0.34" ];
  census_pin emit "PARTIAL-ASSIGNMENT" failures repo_root;
  finish_standard emit failures "PARTIAL-ASSIGNMENT" "PARTIAL-ASSIGNMENT"

(* duplicate-assignment-cells *)
let duplicate_assignment_cell args emit =
  let req = pick args 0 "QOCQ_CONTRACT" in
  let text = H.read_file req in
  let flat = normalise text in
  let failures = ref 0 in
  let pr phrase = present flat phrase in
  let check what phrase =
    check_phrase emit "DUPLICATE-ASSIGNMENT" failures pr what phrase
  in
  let check_absent what phrase =
    check_absent emit "DUPLICATE-ASSIGNMENT" failures pr what phrase
  in
  check "5.1-paragraph-class"
    "A body that writes two updates of one variable is a second class";
  check "5.1-paragraph-row-reading" "the rows admit one assignment per variable";
  check "5.1-paragraph-54"
    "section 5.4 states no next-state construction for two updates of one variable";
  check "5.1-paragraph-fixture"
    "`test/refusals/duplicate-assignment.qnt` is the subject section 9.3 names for the shape";
  check "5.1-paragraph-qnt202-evidence"
    "Quint refuses it at typecheck (`QNT202`, multiple updates of one variable)";
  check "5.1-paragraph-parse-carried"
    "the shape is parse-carried, so the refusal is the classification's";
  check "5.5-rank14-shape" "an action body that assigns one variable twice (section 5.1)";
  check "9.3-fixture-paragraph"
    "The duplicate-assignment refusal of section 5.1 has its own subject";
  check "9.3-parse-carried"
    "`quint typecheck` reports QNT202 (multiple updates of one variable)";
  check "8-ac7-subject" "each `R-CONSTRUCT` construct clause that no corpus entry carries";
  check_absent "5.1-dead-disposal" "so no Qocq refusal arises";
  check_absent "5.1-dead-outside"
    "A body that assigns one variable twice is outside this decision";
  let repo_root = "." in
  let fixture_rel = "test/refusals/duplicate-assignment.qnt" in
  let fixture_path = repo_root ^ "/" ^ fixture_rel in
  let fixture_stat = Ho.exists fixture_path in
  if not fixture_stat then begin
    say emit "FAIL fixture-existence: %s is missing" fixture_rel;
    incr failures
  end;
  if fixture_stat then begin
    say emit "DUPLICATE-ASSIGNMENT fixture-existence ok";
    let body = H.read_file fixture_path in
    let shape_ok =
      H.find_opt "var x: int" body <> None
      && H.find_opt "var y: int" body <> None
      && H.find_opt "x' = x + 1" body <> None
      && H.find_opt "x' = x + 2" body <> None
      && H.find_opt "y' = y" body <> None
    in
    if shape_ok then say emit "DUPLICATE-ASSIGNMENT fixture-shape ok"
    else begin
      say emit "FAIL fixture-shape: %s does not carry the duplicate-update shape"
        fixture_rel;
      incr failures
    end
  end;
  let parse_carried bin =
    let tmp = "/tmp/qocq-f22-" ^ Ho.unique () ^ ".log" in
    let _ =
      run_sh
        (bin ^ " typecheck " ^ sh_quote fixture_path ^ " > " ^ sh_quote tmp
       ^ " 2>&1")
    in
    let sout = H.read_file tmp in
    Ho.rm tmp;
    H.find_opt "QNT202" sout <> None && H.find_opt "parsing failed" sout = None
  in
  if fixture_stat then
    List.iter
      (fun bin ->
        if parse_carried bin then
          say emit "DUPLICATE-ASSIGNMENT fixture-parse-carried %s ok" bin
        else begin
          say emit "FAIL fixture-parse-carried: %s does not parse to a QNT202 under %s"
            fixture_rel bin;
          incr failures
        end)
      [ "quint"; "quint-0.34" ];
  finish_standard emit failures "DUPLICATE-ASSIGNMENT" "DUPLICATE-ASSIGNMENT"

let run_named name args emit =
  match name with
  | "marker-cells" -> marker_cell args emit
  | "init-shape-cell" -> init_shape_cell args emit
  | "init-rule-cells" -> init_rule_cell args emit
  | "declared-set-cells" -> declared_set_cell args emit
  | "state-guard-cells" -> state_guard_cell args emit
  | "next-premise-cells" -> next_premise_cell args emit
  | "step-disjunct-cells" -> step_disjunct_cell args emit
  | "nested-disjunction-cells" -> nested_disjunction_cell args emit
  | "partial-assignment-cells" -> partial_assignment_cell args emit
  | "duplicate-assignment-cells" -> duplicate_assignment_cell args emit
  | _ -> die ("unknown mirror cell: " ^ name)

let run_cell name args =
  let emit s =
    print_endline s;
    flush stdout
  in
  run_named name args emit

let run_family contract corpus pilot bin =
  let all_ok = ref true in
  let emit s =
    if (not (H.has_prefix "RESULT:" s)) && not (H.has_prefix "END-MARKER-" s) then begin
      print_endline s;
      flush stdout
    end
  in
  let note rc = if rc <> 0 then all_ok := false in
  let cells =
    [ ("marker-cells", [ contract; corpus ]);
      ("init-shape-cell", [ contract; corpus; pilot ]);
      ("init-rule-cells", [ contract; corpus; pilot ]);
      ("declared-set-cells", [ contract; corpus; pilot ]);
      ("state-guard-cells", [ contract; corpus; pilot ]);
      ("next-premise-cells", [ contract; pilot ]);
      ("step-disjunct-cells", [ contract ]);
      ("nested-disjunction-cells", [ contract ]);
      ("partial-assignment-cells", [ contract ]);
      ("duplicate-assignment-cells", [ contract ]) ]
  in
  List.iter (fun (name, a) -> note (run_named name a emit)) cells;
  let el, erc = Extra.emitted_run [ corpus; bin ] in
  List.iter emit el;
  note erc;
  let cl, crc = Extra.cli_run [ bin ] in
  List.iter emit cl;
  note crc;
  let sl, src = Extra.spec_mirror_run [ corpus; bin ] in
  List.iter emit sl;
  note src;
  print_endline (if !all_ok then "RESULT: pass" else "RESULT: fail");
  print_endline "END-MARKER-MIRROR-CELLS";
  if !all_ok then 0 else 1
