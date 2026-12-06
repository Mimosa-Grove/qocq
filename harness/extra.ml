(* Ports of the emitted-shape, CLI, spec-mirror, refusal-subject and note-leg
   instruments. Licence: AGPL-3.0-or-later.
   Why: the remaining behavioural cells, byte-identical across runs. The *_run
   functions return evidence lines and an exit code so the mirror family can
   batch them in one process. *)

module H = Hutil

(* string/replace-all: pattern first, every occurrence replaced. *)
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

(* sh-quote: double quotes, backslash, quote, dollar and backtick
   escaped, in the original order. *)
let sh_quote s =
  let s = replace_all "\\" "\\\\" s in
  let s = replace_all "\"" "\\\"" s in
  let s = replace_all "$" "\\$" s in
  let s = replace_all "`" "\\`" s in
  "\"" ^ s ^ "\""

let cells_of line = H.split "\t" (H.trim line)

let nth_or xs i d = match List.nth_opt xs i with Some x -> x | None -> d

let has cells i value = List.nth_opt cells i = Some value

let line_has pat text = H.contains pat text

let pass_fail ok = if ok then "pass" else "fail"

let count_where pred xs = List.length (List.filter pred xs)

(* ------------------------------------------------------------------ *)
(* refusal-subjects                                                     *)
(* ------------------------------------------------------------------ *)

let entry_subjects =
  [ ("test/refusals/const.qnt", "R-CONST");
    ("test/refusals/assume.qnt", "R-ASSUME");
    ("test/refusals/range.qnt", "R-EXPR-RANGE");
    ("test/refusals/arith.qnt", "R-EXPR-ARITH");
    ("test/refusals/construct.qnt", "R-CONSTRUCT");
    ("test/refusals/disjunctive-init.qnt", "R-CONSTRUCT");
    ("test/refusals/duplicate-assignment.qnt", "R-CONSTRUCT");
    ("test/refusals/init-read.qnt", "R-CONSTRUCT");
    ("test/refusals/nested-disjunction.qnt", "R-CONSTRUCT");
    ("test/refusals/non-membership-guard.qnt", "R-CONSTRUCT");
    ("test/refusals/partial-assignment.qnt", "R-CONSTRUCT");
    ("test/refusals/interp.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/strlen.qnt", "R-CONSTRUCT");
    ("test/refusals/strord.qnt", "R-CONSTRUCT");
    ("test/refusals/strcopy2.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/computed.qnt", "R-EXPR-COLLECTION");
    ("test/refusals/companion-shape.qnt", "R-MODULE");
    ("test/refusals/str-key-param.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/str-key-use.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/alias-list-param.qnt", "R-TYPE-LIST");
    ("test/refusals/set-int-param.qnt", "R-TYPE-SET-ELEM");
    ("test/refusals/deep-alias.qnt", "R-TYPE-SET-ELEM");
    ("test/refusals/str-concat-param.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/rec-eq-param.qnt", "R-CONSTRUCT");
    ("test/refusals/step-conjunction.qnt", "R-CONSTRUCT");
    ("test/refusals/step-inline-disjunct.qnt", "R-CONSTRUCT");
    ("test/refusals/set-eq-guard.qnt", "R-EXPR-COLLECTION");
    ("test/refusals/set-eq-collapse.qnt", "R-EXPR-COLLECTION");
    ("test/refusals/pure-val-reads-state.qnt", "R-CONSTRUCT");
    ("test/refusals/pure-def-reads-state.qnt", "R-CONSTRUCT");
    ("test/refusals/pure-fun-reads-state.qnt", "R-CONSTRUCT");
    ("test/refusals/alias-int.qnt", "R-CONSTRUCT");
    ("test/refusals/alias-chain.qnt", "R-CONSTRUCT");
    ("test/refusals/untyped-arith.qnt", "R-CONSTRUCT");
    ("test/refusals/tuple.qnt", "R-CONSTRUCT");
    ("test/refusals/map-str-value.qnt", "R-CONSTRUCT");
    ("test/refusals/map-record-key.qnt", "R-CONSTRUCT");
    ("test/refusals/map-nested.qnt", "R-CONSTRUCT");
    ("test/refusals/map-set-value.qnt", "R-CONSTRUCT");
    ("test/refusals/map-set-key.qnt", "R-CONSTRUCT");
    ("test/refusals/map-str-value-open.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/str-parameter.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/str-record-field.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/str-label-only.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/str-label-field.qnt", "R-TYPE-STR-OPEN");
    ("test/refusals/map-var.qnt", "R-CONSTRUCT");
    ("test/refusals/map-const.qnt", "R-CONSTRUCT");
    ("test/refusals/partial-record.qnt", "R-CONSTRUCT");
    ("test/refusals/unknown-field.qnt", "R-CONSTRUCT");
    ("test/refusals/wrong-field-type.qnt", "R-CONSTRUCT");
    ("test/refusals/unresolved-draw.qnt", "R-CONSTRUCT") ]

let construct_subjects =
  [ ("test/refusals/run.qnt", [ "R-RUN" ]);
    ("test/refusals/prop-value.qnt", [ "R-VAL-SET"; "R-VAL-UNSELECTED" ]);
    ("test/refusals/unselected-val.qnt", [ "R-VAL-UNSELECTED" ]) ]

let report qocq path = cells_of (Hosts.sh_capture (qocq ^ " report " ^ sh_quote path))

let constructs cells =
  if List.length cells >= 5 then nth_or cells 4 "-" else "-"

let run_refusal args =
  let qocq =
    match args with a :: _ -> a | [] -> "_build/default/bin/main.exe"
  in
  let failures = ref [] and rows = ref [ "subject\tkind\tcode\tresult" ] in
  let add_row row = rows := row :: !rows in
  List.iter
    (fun (path, code) ->
      let cells = report qocq path in
      let ok =
        List.length cells >= 3
        && has cells 1 "refuse"
        && has cells 2 code
      in
      if not ok then failures := (path ^ " expected " ^ code) :: !failures;
      add_row (path ^ "\tentry\t" ^ code ^ "\t" ^ pass_fail ok))
    entry_subjects;
  List.iter
    (fun (path, wanted) ->
      let cells = report qocq path in
      let got = constructs cells in
      let ok =
        has cells 1 "emit" && List.for_all (fun w -> line_has w got) wanted
      in
      if not ok then
        failures :=
          (path ^ " expected constructs " ^ String.concat "," wanted ^ " got "
          ^ got)
          :: !failures;
      add_row
        (path ^ "\tconstruct\t" ^ String.concat "," wanted ^ "\t"
        ^ pass_fail ok))
    construct_subjects;
  let unknown_out =
    Hosts.sh_capture
      (qocq ^ " emit " ^ sh_quote "test/refusals/unknown-property.qnt"
      ^ " noSuchProperty")
  in
  let unknown_ok = line_has "EMIT-UNKNOWN-PROPERTY" unknown_out in
  if not unknown_ok then
    failures := "EMIT-UNKNOWN-PROPERTY subject did not fire" :: !failures;
  add_row
    ("test/refusals/unknown-property.qnt\tgate\tEMIT-UNKNOWN-PROPERTY\t"
    ^ pass_fail unknown_ok);
  let companion_out =
    Hosts.sh_capture
      (qocq ^ " emit --strengthen " ^ sh_quote "/nonexistent/companion.qnt"
      ^ " --out /tmp/qocq-companion-refusal "
      ^ sh_quote "test/refusals/companion-missing.qnt")
  in
  let companion_ok = line_has "R-COMPANION-MISSING" companion_out in
  if not companion_ok then
    failures := "R-COMPANION-MISSING subject did not fire" :: !failures;
  add_row
    ("test/refusals/companion-missing.qnt\tgate\tR-COMPANION-MISSING\t"
    ^ pass_fail companion_ok);
  List.iter
    (fun pin ->
      let ok = Hosts.exists pin in
      if not ok then failures := (pin ^ " is absent") :: !failures;
      let code =
        if line_has "moved" pin then "PIN-STATEMENT-MOVED" else "PIN-MISSING"
      in
      add_row (pin ^ "\tgate\t" ^ code ^ "\t" ^ pass_fail ok))
    [ "test/refusals/pin-moved.pin"; "test/refusals/pin-missing.pin" ];
  let second_import_out =
    Hosts.sh_capture
      (qocq ^ " emit --strengthen "
      ^ sh_quote "test/refusals/companion-second-import.qnt"
      ^ " --out /tmp/qocq-companion-second "
      ^ sh_quote "test/refusals/companion-missing.qnt")
  in
  let second_import_ok =
    line_has "R-MODULE" second_import_out
    && line_has "import companionSecondHelper" second_import_out
  in
  if not second_import_ok then
    failures := "R-MODULE second-import companion subject did not fire"
                :: !failures;
  add_row
    ("test/refusals/companion-second-import.qnt\tgate\tR-MODULE\t"
    ^ pass_fail second_import_ok);
  let rows = List.rev !rows in
  H.write_file "refusal-subjects.tsv" (String.concat "\n" rows ^ "\n");
  let failures = List.rev !failures in
  let lines =
    if failures = [] then
      [ "REFUSAL-SUBJECTS rows=" ^ string_of_int (List.length rows);
        "END-MARKER-REFUSAL-SUBJECTS pass" ]
    else
      List.map (fun f -> "REFUSAL-SUBJECT-FAIL " ^ f) failures
      @ [ "END-MARKER-REFUSAL-SUBJECTS fail" ]
  in
  List.iter print_endline lines;
  if failures = [] then 0 else 1

(* ------------------------------------------------------------------ *)
(* spec-mirror                                                          *)
(* ------------------------------------------------------------------ *)

let cwd_of path =
  if H.has_prefix "/" path then path else Sys.getcwd () ^ "/" ^ path

let spec_mirror_run args =
  let corpus =
    match args with
    | a :: _ -> a
    | [] -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let qocq_star =
    match args with _ :: b :: _ -> b | _ -> "_build/default/bin/main.exe"
  in
  let qocq = cwd_of qocq_star in
  let tmp = "/tmp/qocq-mirror-" ^ Hosts.unique () in
  Hosts.mkdir tmp;
  let failures = ref [] and cell_count = ref 0 and lines = ref [] in
  let check name ok =
    incr cell_count;
    if not ok then failures := name :: !failures;
    lines :=
      ("MIRROR " ^ name ^ " " ^ pass_fail ok) :: !lines
  in
  let report path names =
    cells_of
      (Hosts.sh_capture
         (qocq ^ " report " ^ sh_quote path
         ^ (if names = [] then "" else " " ^ String.concat " " names)))
  in
  let field cs i = if List.length cs > i then nth_or cs i "MISSING" else "MISSING" in
  let resolution = corpus ^ "/real/janet-num/specs/impl-resolution.qnt" in
  let _impl = report resolution [] in
  let cl =
    cells_of
      (Hosts.sh_capture (qocq ^ " classify " ^ sh_quote resolution))
  in
  let last = match List.rev cl with x :: _ -> x | [] -> "" in
  check "i_selected_set: a val inv bundle yields one property per conjunct"
    (last = "6");
  let named = report "test/refusals/unknown-property.qnt" [ "nonNegative" ] in
  check "i_named_selects: a command-line name is recorded in the selection cell"
    (field named 8 = "nonNegative");
  check "i_unselected_val: an unselected plain val is a construct refusal"
    (line_has "R-VAL-UNSELECTED"
       (field (report "test/refusals/unselected-val.qnt" []) 4));
  let unknown_out =
    Hosts.sh_capture
      (qocq ^ " emit " ^ sh_quote "test/refusals/unknown-property.qnt"
      ^ " noSuchProperty")
  in
  check "i_unknown_property: a name no property provides writes nothing"
    (line_has "EMIT-UNKNOWN-PROPERTY" unknown_out && Hosts.dir tmp = []);
  let emit_dir = tmp ^ "/emit" in
  Hosts.mkdir emit_dir;
  ignore
    (Hosts.sh
       (qocq ^ " emit --out " ^ sh_quote emit_dir ^ " "
       ^ sh_quote "test/refusals/run.qnt" ^ " > /dev/null 2>&1"));
  let emit_row = cells_of (H.read_file (emit_dir ^ "/run.report")) in
  check "i_emit_artefacts: an emit row writes v, pin and its report"
    (List.mem (field emit_row 6) [ "v,pin"; "v,obligations.v,pin" ]
    && Hosts.exists (emit_dir ^ "/run.v")
    && Hosts.exists (emit_dir ^ "/run.pin"));
  let refuse_dir = tmp ^ "/refuse" in
  Hosts.mkdir refuse_dir;
  ignore
    (Hosts.sh
       (qocq ^ " emit --out " ^ sh_quote refuse_dir ^ " "
       ^ sh_quote "test/refusals/const.qnt" ^ " > /dev/null 2>&1"));
  check "i_refuse_artefacts: a refused entry writes the report alone"
    (Hosts.exists (refuse_dir ^ "/const.report")
    && not (Hosts.exists (refuse_dir ^ "/const.v"))
    && not (Hosts.exists (refuse_dir ^ "/const.pin")));
  let golden_v = H.read_file "test/golden/invariant_basics.v" in
  let shape_names = ref [] in
  List.iter
    (fun line ->
      let t = H.trim line in
      if H.has_prefix "Lemma " t || H.has_prefix "Theorem " t then
        match List.nth_opt (H.split " " t) 1 with
        | Some n
          when H.has_suffix "_reachable" n || H.has_suffix "_refuted" n
               || H.has_suffix "_holds" n || H.has_suffix "_obligation" n ->
            shape_names := n :: !shape_names
        | _ -> ())
    (H.split "\n" golden_v);
  let pin_lines =
    List.filter
      (fun s -> s <> "")
      (H.split "\n" (H.read_file "test/golden/invariant_basics.pin"))
  in
  check "i_pinned: one pin record per pinned statement"
    (List.length pin_lines = List.length !shape_names);
  check "i_header: the emitted header names the spec, stem and version"
    (line_has "qocq 0.2.1" golden_v
    && line_has "spec test/fixtures/invariant-basics.qnt" golden_v
    && line_has "Stem: invariant_basics" golden_v);
  let strengthened =
    cells_of (H.read_file "test/strengthened/companion_missing.report")
  in
  check "i_emit_cells: nine cells on an emit row" (List.length strengthened = 9);
  check "i_artefact_order: v, obligations.v, pin"
    (field strengthened 6 = "v,obligations.v,pin");
  check "i_selection_dash: no command-line name is the dash"
    (field strengthened 8 = "-");
  let refused = report "test/refusals/const.qnt" [] in
  check "i_refuse_cells: code and detail present, artefacts and unresolved dashes"
    (field refused 1 = "refuse"
    && field refused 2 = "R-CONST"
    && field refused 3 <> ""
    && field refused 6 = "-"
    && field refused 7 = "-");
  check "i_construct_order: the constructs cell follows the table order"
    (field (report "test/refusals/prop-value.qnt" []) 4
    = "R-VAL-SET,R-VAL-UNSELECTED");
  check "i_path_present: the path cell is the path as given"
    (field refused 0 = "test/refusals/const.qnt");
  check "i_malformed_rejected: every emitted row has nine cells"
    (List.length refused = 9);
  List.iter
    (fun f ->
      let p = tmp ^ "/" ^ f in
      if Hosts.exists p then begin
        List.iter (fun g -> Hosts.rm (p ^ "/" ^ g)) (Hosts.dir p);
        Hosts.rmdir p
      end)
    (Hosts.dir tmp);
  Hosts.rmdir tmp;
  let failures = List.rev !failures in
  let tail =
    if failures = [] then
      [ "MIRROR models=3 cells=" ^ string_of_int !cell_count;
        "END-MARKER-MIRROR pass" ]
    else
      List.map (fun f -> "MIRROR-FAIL " ^ f) failures
      @ [ "END-MARKER-MIRROR fail" ]
  in
  (List.rev !lines @ tail, if failures = [] then 0 else 1)

(* ------------------------------------------------------------------ *)
(* note-leg-test                                                        *)
(* ------------------------------------------------------------------ *)

let note_cells line =
  List.filter (fun c -> c <> "") (List.map H.trim (H.split "|" line))

let mutate text =
  let out = Buffer.create (String.length text) in
  let done_ = ref false in
  List.iter
    (fun line ->
      let t = H.trim line in
      let row =
        H.has_prefix "| real/" t || H.has_prefix "| synthetic/" t
        || H.has_prefix "| third-party/" t
      in
      if (not !done_) && row then begin
        let cs = note_cells t in
        if List.nth_opt cs 1 = Some "refuse" then begin
          Buffer.add_string out
            ("| " ^ nth_or cs 0 "" ^ " | " ^ nth_or cs 1 "" ^ " | "
            ^ nth_or cs 2 "" ^ " | BOGUS-NOTE |");
          done_ := true
        end
        else Buffer.add_string out line
      end
      else Buffer.add_string out line;
      Buffer.add_char out '\n')
    (H.split "\n" text);
  if not !done_ then failwith "no refuse row found to mutate";
  Buffer.contents out

let run_note_leg args =
  let req_path =
    match args with
    | a :: _ -> a
    | [] -> (
        match Sys.getenv_opt "QOCQ_CONTRACT" with
        | Some p -> p
        | None -> failwith "QOCQ_CONTRACT is not set")
  in
  let corpus_root =
    match args with
    | _ :: b :: _ -> b
    | _ -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let text = H.read_file req_path in
  let mutated = mutate text in
  let tmp = "/tmp/qocq-noteleg-" ^ Hosts.unique () in
  let log = tmp ^ ".log" in
  H.write_file tmp mutated;
  let cmd =
    sh_quote Sys.executable_name ^ " census " ^ sh_quote corpus_root ^ " "
    ^ sh_quote tmp ^ " > " ^ sh_quote log ^ " 2>&1"
  in
  let rc = Hosts.sh cmd in
  let out = H.read_file log in
  let caught = line_has "NOTE-DIFF" out in
  Printf.printf "MUTATION mutated=%s census_rc=%d note_diff=%s\n" tmp rc
    (if caught then "yes" else "no");
  Hosts.rm tmp;
  Hosts.rm log;
  print_endline "END-MARKER-NOTE-LEG";
  if rc <> 0 && caught then 0 else 1

(* ------------------------------------------------------------------ *)
(* emitted-cells                                                       *)
(* ------------------------------------------------------------------ *)

let emitted_run args =
  let corpus =
    match args with
    | a :: _ -> a
    | [] -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let qocq_star =
    match args with _ :: b :: _ -> b | _ -> "_build/default/bin/main.exe"
  in
  let qocq = cwd_of qocq_star in
  let rocq =
    match Sys.getenv_opt "QOCQ_ROCQ" with Some r -> r | None -> "rocq"
  in
  let dir = "/tmp/qocq-emitted-" ^ Hosts.unique () in
  Hosts.mkdir dir;
  let failures = ref [] and lines = ref [] in
  let check name ok =
    if not ok then failures := name :: !failures;
    lines := ("EMITTED " ^ name ^ " " ^ pass_fail ok) :: !lines
  in
  let content name =
    let p = dir ^ "/" ^ name in
    if Hosts.exists p then H.read_file p else ""
  in
  let emit path =
    Hosts.sh
      (sh_quote qocq ^ " emit --out " ^ sh_quote dir ^ " " ^ sh_quote path
      ^ " > " ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
  in
  let compile name =
    Hosts.sh
      (sh_quote rocq ^ " compile -Q lib \"\" " ^ sh_quote (dir ^ "/" ^ name)
      ^ " > " ^ sh_quote (dir ^ "/compile-" ^ name ^ ".log") ^ " 2>&1")
  in
  let has file needle = line_has needle (content file) in
  let count_lines pat text =
    count_where (fun l -> line_has pat l) (H.split "\n" text)
  in
  let fixtures =
    [ ("test/fixtures/map-record.qnt", "map_record.v");
      ("test/fixtures/keywords.qnt", "keywords.v");
      ("test/fixtures/bool-membership.qnt", "bool_membership.v");
      ("test/fixtures/drawn-init.qnt", "drawn_init.v");
      ("test/fixtures/pin-order.qnt", "pin_order.v");
      ("test/fixtures/pure-def-params.qnt", "pure_def_params.v");
      ("test/fixtures/untyped-const.qnt", "untyped_const.v");
      ("test/fixtures/set-bool.qnt", "set_bool.v");
      ("test/fixtures/stutter-only.qnt", "stutter_only.v");
      ("test/fixtures/empty-set.qnt", "empty_set.v");
      ("test/fixtures/dup-step.qnt", "dup_step.v");
      ("test/fixtures/rec-update.qnt", "rec_update.v");
      ("test/fixtures/init-in-step.qnt", "init_in_step.v");
      ("test/fixtures/str-const.qnt", "str_const.v");
      ("test/fixtures/str-field-lit.qnt", "str_field_lit.v");
      ("test/fixtures/str-set-lit.qnt", "str_set_lit.v");
      ("test/fixtures/str-param-lit.qnt", "str_param_lit.v");
      ("test/fixtures/map-bool-key.qnt", "map_bool_key.v");
      ("test/fixtures/map-bool-value.qnt", "map_bool_value.v");
      ("test/fixtures/map-sum.qnt", "map_sum.v");
      ("test/fixtures/rec-map.qnt", "rec_map.v");
      ("test/fixtures/operators.qnt", "operators.v");
      ("test/fixtures/record-arg-order.qnt", "record_arg_order.v");
      ("test/fixtures/declared-set-arg.qnt", "declared_set_arg.v");
      ("test/fixtures/declared-set-var.qnt", "declared_set_var.v");
      ("test/fixtures/declared-set-draw.qnt", "declared_set_draw.v");
      ("test/fixtures/with-record-literal.qnt", "with_record_literal.v");
      ("test/fixtures/if-record-branches.qnt", "if_record_branches.v");
      ("test/fixtures/duplicate-record.qnt", "duplicate_record.v");
      ("test/fixtures/canonical-record.qnt", "canonical_record.v");
      ("test/fixtures/collision-map-read.qnt", "collision_map_read.v");
      ("test/fixtures/collision-map-domain.qnt", "collision_map_domain.v");
      ("test/fixtures/collision-map-guard.qnt", "collision_map_guard.v");
      ("test/fixtures/collision-map-set.qnt", "collision_map_set.v");
      ("test/fixtures/collision-projection.qnt", "collision_projection.v");
      ("test/fixtures/collision-type-constant.qnt",
       "collision_type_constant.v");
      ("test/fixtures/collision-type-eqb.qnt", "collision_type_eqb.v");
      ("test/fixtures/collision-sum-eqb.qnt", "collision_sum_eqb.v");
      ("test/fixtures/collision-record-ctor.qnt", "collision_record_ctor.v");
      ("test/fixtures/collision-ctor-name.qnt", "collision_ctor_name.v");
      ("test/fixtures/collision-str-constructor.qnt",
       "collision_str_constructor.v");
      ("test/fixtures/collision-strlit-type.qnt", "collision_strlit_type.v");
      ("test/fixtures/collision-machine-name.qnt", "collision_machine_name.v");
      ("test/fixtures/collision-next-constructor.qnt",
       "collision_next_constructor.v");
      ("test/fixtures/collision-property-lemma.qnt",
       "collision_property_lemma.v");
      ("test/fixtures/collision-anon-type.qnt", "collision_anon_type.v");
      ("test/fixtures/collision-anon-siblings.qnt", "collision_anon_siblings.v");
      ("test/fixtures/collision-escape-user.qnt", "collision_escape_user.v");
      ("test/fixtures/collision-escape-generated.qnt",
       "collision_escape_generated.v");
      ("test/fixtures/collision-escape-chain.qnt", "collision_escape_chain.v");
      ("test/fixtures/collision-escape-ctor-user.qnt",
       "collision_escape_ctor_user.v");
      ("test/fixtures/collision-escape-type.qnt", "collision_escape_type.v");
      ("test/fixtures/collision-escape-var.qnt", "collision_escape_var.v");
      ("test/fixtures/type-var.qnt", "type_var.v");
      ("test/fixtures/type-var-control.qnt", "type_var_control.v");
      ("test/fixtures/type-ctor.qnt", "type_ctor.v");
      ("test/fixtures/type-ctor-control.qnt", "type_ctor_control.v");
      ("test/fixtures/var-ctor.qnt", "var_ctor.v");
      ("test/fixtures/var-ctor-control.qnt", "var_ctor_control.v");
      ("test/fixtures/gallina-z-var.qnt", "gallina_z_var.v");
      ("test/fixtures/gallina-z-ctor.qnt", "gallina_z_ctor.v");
      ("test/fixtures/gallina-list-var.qnt", "gallina_list_var.v");
      ("test/fixtures/gallina-list-ctor.qnt", "gallina_list_ctor.v");
      ("test/fixtures/gallina-nil-var.qnt", "gallina_nil_var.v");
      ("test/fixtures/gallina-nil-ctor.qnt", "gallina_nil_ctor.v");
      ("test/fixtures/gallina-in-var.qnt", "gallina_in_var.v");
      ("test/fixtures/gallina-in-ctor.qnt", "gallina_in_ctor.v");
      ("test/fixtures/gallina-true-ctor.qnt", "gallina_true_ctor.v");
      ("test/fixtures/gallina-false-ctor.qnt", "gallina_false_ctor.v");
      ("test/fixtures/gallina-false-var.qnt", "gallina_false_var.v");
      ("test/fixtures/gallina-repeat-ctor.qnt", "gallina_repeat_ctor.v");
      ("test/fixtures/gallina-vocabulary.qnt", "gallina_vocabulary.v") ]
  in
  List.iter
    (fun (spec, out) ->
      let rc = emit spec in
      check ("emit_" ^ H.sub out 0 (String.length out - 2)) (rc = 0))
    fixtures;
  check "emit_collision_clause_def"
    (Hosts.sh
       (sh_quote qocq ^ " emit --strengthen "
       ^ sh_quote "test/fixtures/collision-clause-def-strength.qnt"
       ^ " --out " ^ sh_quote dir ^ " "
       ^ sh_quote "test/fixtures/collision-clause-def.qnt"
       ^ " > " ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
    = 0);
  check "emit_collision_clause_pair"
    (Hosts.sh
       (sh_quote qocq ^ " emit --strengthen "
       ^ sh_quote "test/fixtures/collision-clause-pair-strength.qnt"
       ^ " --out " ^ sh_quote dir ^ " "
       ^ sh_quote "test/fixtures/collision-clause-pair.qnt"
       ^ " > " ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
    = 0);
  let needles =
    [ ("map_read_escaped", "collision_map_read.v",
       "Definition read_map_Z_Z_q (k : Z) : Z :=");
      ("map_read_helper", "collision_map_read.v",
       "Definition read_map_Z_Z (m : Z -> Z) (k : Z) : Z :=");
      ("map_domain_escaped", "collision_map_domain.v",
       "Definition map_domain_Z_Z_q (k : Z) : Z :=");
      ("map_guard_escaped", "collision_map_guard.v",
       "Definition read_map_Z_Z_guard_q (k : Z) : Z :=");
      ("map_set_escaped", "collision_map_set.v",
       "Definition setMap_Z_Z_q (k : Z) : Z :=");
      ("projection_escaped", "collision_projection.v",
       "Definition f_R_q_x_q (k : Z) : Z :=");
      ("projection_kept", "collision_projection.v", "f_R_q_x : Z;");
      ("type_constant_escaped", "collision_type_constant.v",
       "Definition T_R_q_q (k : Z) : Z :=");
      ("type_constant_kept", "collision_type_constant.v", "Record T_R_q : Type");
      ("type_eqb_escaped", "collision_type_eqb.v", "Record T_R_q_eqb_q : Type");
      ("type_eqb_kept", "collision_type_eqb.v",
       "Definition T_R_q_eqb (a b : T_R_q) : bool :=");
      ("sum_eqb_escaped", "collision_sum_eqb.v",
       "Definition T_R_q_eqb_q (k : Z) : Z :=");
      ("record_ctor_escaped", "collision_record_ctor.v",
       "Definition mk_R_q_q (k : Z) : Z :=");
      ("ctor_name_escaped", "collision_ctor_name.v", "| Next_tick_q");
      ("ctor_name_kept", "collision_ctor_name.v",
       "| Next_tick : forall s, Next s (tick s).");
      ("str_constructor_escaped", "collision_str_constructor.v",
       "Definition str_hi_q (k : Z) : Z :=");
      ("strlit_type_escaped", "collision_strlit_type.v",
       "Definition StrLit_q (k : Z) : Z :=");
      ("machine_name_escaped", "collision_machine_name.v",
       "Definition Reachable_init_q (k : Z) : Z :=");
      ("next_constructor_escaped", "collision_next_constructor.v",
       "Definition Next_tick_q (k : Z) : Z :=");
      ("property_lemma_escaped", "collision_property_lemma.v",
       "Definition cap_init_q (k : Z) : Z :=");
      ("property_var_escaped", "collision_property_lemma.v", "cap_holds_q : Z;");
      ("property_lemma_kept", "collision_property_lemma.v",
       "Lemma cap_init : cap init_state.");
      ("anon_type_kept", "collision_anon_type.v", "Record T_Rec_vh : Type");
      ("anon_type_derived", "collision_anon_type.v", "Record T_Rec_vh1 : Type");
      ("anon_siblings_projection", "collision_anon_siblings.v", "f_Rec_a_b_c1 :");
      ("clause_def_escaped", "collision_clause_def.v",
       "Definition st_cap_q (k : Z) : Z :=");
      ("clause_def_kept", "collision_clause_def.v",
       "Definition st_cap (s : State) : Prop :=");
      ("escape_user_escaped", "collision_escape_user.v",
       "Definition f_Pair_x_q (k : Z) : Z :=");
      ("escape_user_closure", "collision_escape_user.v",
       "Definition f_Pair_x_q_q (k : Z) : Z :=");
      ("escape_generated_closure", "collision_escape_generated.v",
       "Definition T_X_q_q (k : Z) : Z :=");
      ("escape_generated_kept", "collision_escape_generated.v",
       "Record T_X_q : Type");
      ("escape_chain_first", "collision_escape_chain.v",
       "Definition f_Pair_x_q (k : Z) : Z :=");
      ("escape_chain_second", "collision_escape_chain.v",
       "Definition f_Pair_x_q_q (k : Z) : Z :=");
      ("escape_chain_third", "collision_escape_chain.v",
       "Definition f_Pair_x_q_q_q (k : Z) : Z :=");
      ("escape_ctor_kept", "collision_escape_ctor_user.v", "| Next_tick_q");
      ("escape_ctor_user_closure", "collision_escape_ctor_user.v",
       "Definition Next_tick_q_q (k : Z) : Z :=");
      ("escape_type_escaped", "collision_escape_type.v", "Record T_R_q_q : Type");
      ("escape_type_closure", "collision_escape_type.v",
       "Record T_R_q_q_q : Type");
      ("escape_var_escaped", "collision_escape_var.v", "cap_holds_q : Z;");
      ("escape_var_closure", "collision_escape_var.v", "cap_holds_q_q : Z;") ]
  in
  List.iter (fun (name, file, needle) -> check ("collision_" ^ name) (has file needle))
    needles;
  check "collision_property_lemma_no_obligation"
    (not (Hosts.exists (dir ^ "/collision_property_lemma.obligations.v")));
  let clause_pair = content "collision_clause_pair.v" in
  let clause_pair_obl = content "collision_clause_pair.obligations.v" in
  check "clause_pair_first_definition"
    (count_lines "Definition st_end_q_q " clause_pair = 1);
  check "clause_pair_second_definition"
    (count_lines "Definition st_end_q_q_q " clause_pair = 1);
  check "clause_pair_no_bare_definition"
    (not (line_has "Definition st_end_q (s" clause_pair));
  check "clause_pair_property_conjunct"
    (line_has "st_end_q_q s)" clause_pair_obl
    && line_has "st_end_q_q_q s)" clause_pair_obl);
  check "clause_pair_obligation_is_the_property"
    (line_has "cap_obligation" (content "collision_clause_pair.pin"));
  check "emit_clause_var"
    (Hosts.sh
       (sh_quote qocq ^ " emit --strengthen "
       ^ sh_quote "test/fixtures/clause-var-strength.qnt" ^ " --out "
       ^ sh_quote dir ^ " " ^ sh_quote "test/fixtures/clause-var.qnt" ^ " > "
       ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
    = 0);
  check "emit_clause_var_control"
    (Hosts.sh
       (sh_quote qocq ^ " emit --strengthen "
       ^ sh_quote "test/fixtures/clause-var-control-strength.qnt" ^ " --out "
       ^ sh_quote dir ^ " " ^ sh_quote "test/fixtures/clause-var-control.qnt"
       ^ " > " ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
    = 0);
  check "emit_clause_ctor"
    (Hosts.sh
       (sh_quote qocq ^ " emit --strengthen "
       ^ sh_quote "test/fixtures/clause-ctor-strength.qnt" ^ " --out "
       ^ sh_quote dir ^ " " ^ sh_quote "test/fixtures/clause-ctor.qnt" ^ " > "
       ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
    = 0);
  check "emit_clause_ctor_control"
    (Hosts.sh
       (sh_quote qocq ^ " emit --strengthen "
       ^ sh_quote "test/fixtures/clause-ctor-control-strength.qnt" ^ " --out "
       ^ sh_quote dir ^ " " ^ sh_quote "test/fixtures/clause-ctor-control.qnt"
       ^ " > " ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1")
    = 0);
  List.iter
    (fun s ->
      check ("no_obligation_" ^ s)
        (not (Hosts.exists (dir ^ "/" ^ s ^ ".obligations.v"))))
    [ "collision_escape_user"; "collision_escape_generated";
      "collision_escape_chain"; "collision_escape_ctor_user";
      "collision_escape_type"; "collision_escape_var" ];
  check "escape_generated_bare_absent"
    (not (line_has "Definition T_X (k : Z)" (content "collision_escape_generated.v")));
  check "cross_type_var_type_kept" (has "type_var.v" "Record T_X : Type");
  check "cross_type_var_var_escaped" (has "type_var.v" "T_X_q : Z");
  check "cross_type_var_control_var" (has "type_var_control.v" "T_X_q : Z");
  check "cross_type_ctor_type_kept" (has "type_ctor.v" "Record T_X : Type");
  check "cross_type_ctor_ctor_escaped" (has "type_ctor.v" "| T_X_q.");
  check "cross_type_ctor_control_ctor" (has "type_ctor_control.v" "| T_X_q.");
  check "cross_var_ctor_ctor_kept" (has "var_ctor.v" "| end_q.");
  check "cross_var_ctor_var_escaped" (has "var_ctor.v" "end_q_q : Z");
  check "cross_var_ctor_control_var" (has "var_ctor_control.v" "end_x : Z");
  check "cross_clause_var_var_kept" (has "clause_var.v" "st_end_q : Z");
  check "cross_clause_var_clause_escaped"
    (has "clause_var.v" "Definition st_end_q_q (s : State) : Prop :=");
  check "cross_clause_var_control_var" (has "clause_var_control.v" "st_end : Z");
  check "cross_clause_var_control_clause"
    (has "clause_var_control.v" "Definition st_end_q (s : State) : Prop :=");
  check "cross_clause_ctor_ctor_kept" (has "clause_ctor.v" "| st_end_q.");
  check "cross_clause_ctor_clause_escaped"
    (has "clause_ctor.v" "Definition st_end_q_q (s : State) : Prop :=");
  check "cross_clause_ctor_control_ctor" (has "clause_ctor_control.v" "| st_end.");
  check "cross_clause_ctor_control_clause"
    (has "clause_ctor_control.v" "Definition st_end_q (s : State) : Prop :=");
  let reserved =
    [ ("reserved_z_var", "gallina_z_var.v", "Z_q : Z;");
      ("reserved_z_ctor", "gallina_z_ctor.v", "| Z_q");
      ("reserved_list_var", "gallina_list_var.v", "list_q : Z;");
      ("reserved_list_ctor", "gallina_list_ctor.v", "| list_q");
      ("reserved_list_use", "gallina_list_ctor.v", "s_q : (list T_K)");
      ("reserved_nil_var", "gallina_nil_var.v", "nil_q : Z;");
      ("reserved_nil_ctor", "gallina_nil_ctor.v", "| nil_q");
      ("reserved_nil_use", "gallina_nil_ctor.v", "(mkState (A :: nil))");
      ("reserved_in_var", "gallina_in_var.v", "In_q : Z;");
      ("reserved_in_ctor", "gallina_in_ctor.v", "| In_q");
      ("reserved_true_ctor", "gallina_true_ctor.v", "| True_q");
      ("reserved_true_use", "gallina_true_ctor.v",
       "Definition witness (s : State) : Prop :=");
      ("reserved_false_ctor", "gallina_false_ctor.v", "| False_q");
      ("reserved_false_var", "gallina_false_var.v", "False_q : Z;");
      ("reserved_repeat_ctor", "gallina_repeat_ctor.v", "| repeat_q");
      ("reserved_vocabulary_prop", "gallina_vocabulary.v", "| Prop_q");
      ("reserved_vocabulary_in_range", "gallina_vocabulary.v",
       "| quint_in_range_q");
      ("reserved_vocabulary_n", "gallina_vocabulary.v", "| N_q") ]
  in
  List.iter
    (fun (name, file, needle) -> check ("reserved_" ^ name) (has file needle))
    reserved;
  List.iter
    (fun s ->
      check ("reserved_refutation_" ^ s)
        (has (s ^ ".v") " -> False." && has (s ^ ".v") "_refuted :");
      check ("reserved_refutation_no_obligation_" ^ s)
        (not (Hosts.exists (dir ^ "/" ^ s ^ ".obligations.v"))))
    [ "gallina_false_var"; "gallina_false_ctor" ];
  let map_record = content "map_record.v" in
  check "record_literal" (line_has "f_Outer_inner :=" map_record);
  check "record_projection" (line_has "f_Pair_a" map_record);
  check "map_helper" (line_has "Definition setMap_Z_Z" map_record);
  check "map_read"
    (line_has "Definition readAt (m : (Z -> Z)) (k : Z)" map_record);
  check "map_guard" (line_has "Definition map_domain_Z_Z" map_record);
  check "map_guard_lemma" (line_has "Lemma read_map_Z_Z_guard" map_record);
  check "map_read_guarded" (line_has "(read_map_Z_Z m k)" map_record);
  let rec_map = content "rec_map.v" in
  check "declared_type_map_helper" (line_has "Definition read_map_Z_Z" rec_map);
  check "declared_type_map_guard" (line_has "Definition map_domain_Z_Z" rec_map);
  check "declared_type_map_read"
    (line_has "(read_map_Z_Z (f_R_q_m r) 0)" rec_map);
  check "call_argument_record_field_set"
    (line_has
       "(geta {| f_R_q_b := (f_R_q_b (r s)); f_R_q_a := (f_R_q_a (r s)); |})"
       (content "record_arg_order.obligations.v"));
  check "call_argument_shared_body"
    (line_has
       "(geta {| f_R_q_a := (f_R_q_a (r s)); f_R_q_b := (f_R_q_b (r s)); |})"
       (content "duplicate_record.obligations.v"));
  check "with_operand_record_literal"
    (line_has "f_R_q_a := (f_R_q_a {| f_R_q_a :="
       (content "with_record_literal.v"));
  check "if_branch_record_literals"
    (line_has "(if (Z.ltb 1 2) then {| f_R_q_a := 1"
       (content "if_record_branches.v"));
  check "declared_set_state_var"
    (line_has "(mkState (nil : list bool))" (content "declared_set_var.v"));
  check "declared_set_call_argument"
    (line_has "(f (nil : list bool))" (content "declared_set_arg.v"));
  check "declared_set_draw_element"
    (line_has "Definition init_state (x : bool)" (content "declared_set_draw.v"));
  let canonical = content "canonical_record.v" in
  check "canonical_record_one_declaration"
    (count_lines "Record T_R_q" canonical = 1
    && not (line_has "T_S_q" canonical));
  check "canonical_record_state_field" (line_has "s_q : T_R_q" canonical);
  let stutter_only = content "stutter_only.v" in
  check "stutter_only_closed_next"
    (line_has "Inductive Next : State -> State -> Prop := ." stutter_only);
  check "empty_set_typed_nil"
    (line_has "(nil : list bool)" (content "empty_set.v"));
  let dup_step = content "dup_step.v" in
  check "dup_step_one_definition"
    (count_where (fun l -> line_has "Definition bump" l) (H.split "\n" dup_step)
    = 1);
  check "dup_step_one_constructor"
    (count_where (fun l -> line_has "| Next_bump" l) (H.split "\n" dup_step) = 1);
  check "record_update"
    (line_has "f_Point_x := ((f_Point_x (p s)) + 1)" (content "rec_update.v"));
  let init_in_step = content "init_in_step.v" in
  check "init_in_step_constructor"
    (line_has "| Next_init : forall s, Next s init_state" init_in_step);
  check "init_in_step_no_definition"
    (not (line_has "Definition init " init_in_step));
  let str_const = content "str_const.v" in
  check "str_const_literal_key"
    (line_has "Definition Annotated : StrLit := str_a." str_const
    && line_has "Definition Alias : StrLit := str_a." str_const);
  check "str_const_guard_true" (line_has "(Annotated = str_a)" str_const);
  let keywords = content "keywords.v" in
  check "keyword_escape" (line_has "end_q : Z" keywords);
  check "state_parameter_escape" (line_has "(s_q s)" keywords);
  let bool_membership = content "bool_membership.v" in
  check "membership_bool" (line_has "quint_mem_b" bool_membership);
  let drawn = content "drawn_init.v" in
  check "drawn_init_quantifier"
    (line_has "countNonNegative_init : forall (m : Z)" drawn);
  check "drawn_reachable_quantifier"
    (line_has "Reachable_init : forall (m : Z)" drawn);
  let pin_lines =
    List.filter
      (fun s -> s <> "")
      (H.split "\n" (H.trim (content "pin_order.pin")))
  in
  check "pin_order_proved_first"
    (List.length pin_lines = 2
    && match pin_lines with
       | a :: b :: _ ->
           line_has "taut_holds" a && line_has "neverOne_obligation" b
       | _ -> false);
  List.iter
    (fun (rel, out) ->
      let rc = emit (corpus ^ "/" ^ rel) in
      check ("corpus_emit_" ^ out) (rc = 0))
    [ ("real/janet-stats/specs/iterative-solver.qnt", "iterative_solver.v");
      ("real/janet-num/specs/impl-resolution.qnt", "impl_resolution.v");
      ("real/mark-task/specs/default_values.qnt", "default_values.v") ];
  let semantics_rc =
    Hosts.sh (sh_quote rocq ^ " compile -Q lib \"\" lib/quint_semantics.v")
  in
  check "semantics_module" (semantics_rc = 0);
  let obligations = ref 0 in
  List.iter
    (fun f ->
      if H.has_suffix ".obligations.v" f then begin
        incr obligations;
        let copy_name = "Obligations" ^ string_of_int !obligations ^ ".v" in
        H.write_file (dir ^ "/" ^ copy_name) (content f);
        check
          ("compile_obligations_" ^ string_of_int !obligations)
          (compile copy_name = 0)
      end
      else if H.has_suffix ".v" f then
        check ("compile_" ^ f) (compile f = 0))
    (Hosts.dir_sorted dir);
  List.iter (fun f -> Hosts.rm (dir ^ "/" ^ f)) (Hosts.dir dir);
  Hosts.rmdir dir;
  let failures = List.rev !failures in
  let tail =
    if failures = [] then [ "END-MARKER-EMITTED-CELLS pass" ]
    else
      List.map (fun f -> "EMITTED-FAIL " ^ f) failures
      @ [ "END-MARKER-EMITTED-CELLS fail" ]
  in
  (List.rev !lines @ tail, if failures = [] then 0 else 1)

(* ------------------------------------------------------------------ *)
(* cli-cells                                                            *)
(* ------------------------------------------------------------------ *)

let cli_spec =
  String.concat "\n"
    [ "module Mix {"; "  var n: int"; ""; "  action init = all { n' = 0 }";
      "  action bump = all { n' = n + 1 }"; "  action step = any { bump }"; "";
      "  invariant nonNegative = n >= 0"; "}" ]

let cli_run args =
  let qocq_star =
    match args with a :: _ -> a | [] -> "_build/default/bin/main.exe"
  in
  let qocq = cwd_of qocq_star in
  let tmp = "/tmp/qocq-cli-" ^ Hosts.unique () in
  Hosts.mkdir tmp;
  let failures = ref [] and lines = ref [] in
  let check name ok =
    if not ok then failures := name :: !failures;
    lines := ("CLI " ^ name ^ " " ^ pass_fail ok) :: !lines
  in
  let copy from to_ = H.write_file to_ (H.read_file from) in
  let spec_dir = tmp ^ "/spec" in
  Hosts.mkdir spec_dir;
  H.write_file (spec_dir ^ "/mix.qnt") cli_spec;
  let spec_rc =
    Hosts.sh
      (sh_quote qocq ^ " emit " ^ sh_quote (spec_dir ^ "/mix.qnt") ^ " > "
      ^ sh_quote (tmp ^ "/default_out.log") ^ " 2>&1")
  in
  check "default_out_exit" (spec_rc = 0);
  check "default_out_v" (Hosts.exists (spec_dir ^ "/mix.v"));
  check "default_out_pin" (Hosts.exists (spec_dir ^ "/mix.pin"));
  check "default_out_report" (Hosts.exists (spec_dir ^ "/mix.report"));
  let noproc_dir = tmp ^ "/noproc" in
  Hosts.mkdir noproc_dir;
  let noproc_log = tmp ^ "/noproc.log" in
  let noproc_rc =
    Hosts.sh
      ("QOCQ_ROCQ=/nonexistent/rocq " ^ sh_quote qocq ^ " emit --out "
      ^ sh_quote noproc_dir ^ " " ^ sh_quote "test/fixtures/invariant-basics.qnt"
      ^ " > " ^ sh_quote noproc_log ^ " 2>&1")
  in
  check "prover_missing_nonzero" (noproc_rc <> 0);
  check "prover_missing_no_artefact" (Hosts.dir noproc_dir = []);
  let pin_dir = tmp ^ "/pin" in
  Hosts.mkdir pin_dir;
  copy "test/golden/invariant_basics.v" (pin_dir ^ "/invariant_basics.v");
  copy "test/golden/invariant_basics.pin" (pin_dir ^ "/invariant_basics.pin");
  copy "test/golden/invariant_basics.report"
    (pin_dir ^ "/invariant_basics.report");
  let original = H.read_file (pin_dir ^ "/invariant_basics.v") in
  H.write_file (pin_dir ^ "/invariant_basics.v")
    (replace_all "reviewedByHand s." "reviewedByHand (* note *) s." original);
  let pin_log = pin_dir ^ "/out.log" in
  let pin_rc =
    Hosts.sh
      (sh_quote qocq ^ " emit --check --out " ^ sh_quote pin_dir
      ^ " test/fixtures/invariant-basics.qnt > " ^ sh_quote pin_log ^ " 2>&1")
  in
  let pin_out = H.read_file pin_log in
  check "comment_drift_drift"
    (pin_rc <> 0 && line_has "DRIFT" pin_out);
  check "comment_drift_no_move"
    (not (line_has "PIN-STATEMENT-MOVED" pin_out));
  let sem = "lib/quint_semantics.vo" in
  let sem_bak = tmp ^ "/quint_semantics.vo.bak" in
  let tc_dir = tmp ^ "/toolchain" in
  let tc_log = tmp ^ "/toolchain.log" in
  check "semantics_present_artefact_present" (Hosts.exists sem);
  if not (Hosts.exists sem) then ()
  else begin
    Hosts.mkdir tc_dir;
    copy sem sem_bak;
    Hosts.rm sem;
    let tc_rc =
      Hosts.sh
        (sh_quote qocq ^ " emit --out " ^ sh_quote tc_dir
        ^ " test/fixtures/pin-order.qnt > " ^ sh_quote tc_log ^ " 2>&1")
    in
    copy sem_bak sem;
    Hosts.rm sem_bak;
    check "semantics_missing_exit2" (tc_rc = 2);
    check "semantics_missing_no_artefact" (Hosts.dir tc_dir = []);
    check "semantics_missing_names_the_class"
      (line_has "required library not on the load path" (H.read_file tc_log))
  end;
  let esc_dir = tmp ^ "/escape" in
  Hosts.mkdir esc_dir;
  let escape_run tag cmd =
    let log = esc_dir ^ "/" ^ tag ^ ".log" in
    let rc =
      Hosts.sh ("QOCQ_ESCAPE_BOUND=0 " ^ cmd ^ " > " ^ sh_quote log ^ " 2>&1")
    in
    (rc, H.read_file log)
  in
  List.iter
    (fun (tag, cmd) ->
      let rc, out = escape_run tag cmd in
      check ("escape_bound_" ^ tag ^ "_exit2") (rc = 2);
      check
        ("escape_bound_" ^ tag ^ "_named")
        (line_has "qocq: identifier escape did not settle within" out
        && line_has "rounds" out))
    [ ("emit",
       sh_quote qocq ^ " emit --out " ^ sh_quote (esc_dir ^ "/emit-out")
       ^ " test/fixtures/type-var.qnt");
      ("check",
       sh_quote qocq ^ " emit --check --out " ^ sh_quote (esc_dir ^ "/check-out")
       ^ " test/fixtures/type-var.qnt");
      ("classify", sh_quote qocq ^ " classify test/fixtures/type-var.qnt");
      ("report", sh_quote qocq ^ " report test/fixtures/type-var.qnt") ];
  check "escape_bound_emit_no_artefact"
    (not (Hosts.exists (esc_dir ^ "/emit-out"))
    || Hosts.dir (esc_dir ^ "/emit-out") = []);
  ignore (Hosts.sh ("rm -rf " ^ sh_quote tmp));
  let failures = List.rev !failures in
  let tail =
    if failures = [] then [ "END-MARKER-CLI-CELLS pass" ]
    else
      List.map (fun f -> "CLI-FAIL " ^ f) failures
      @ [ "END-MARKER-CLI-CELLS fail" ]
  in
  (List.rev !lines @ tail, if failures = [] then 0 else 1)

let emit_lines (lines, rc) =
  List.iter print_endline lines;
  rc

let run_emitted args = emit_lines (emitted_run args)
let run_cli args = emit_lines (cli_run args)
let run_spec_mirror args = emit_lines (spec_mirror_run args)
