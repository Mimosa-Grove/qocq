(* Census family, port 3: the admitted-grammar node-class coverage cell.
   Licence: AGPL-3.0-or-later.
   Why: the cell charges every admitted grammar class, writes the
   node-classes.tsv artefact, and runs the package's own report subcommand. *)

module H = Hutil

type entry = {
  probe : string;
  verdict : string;
  code : string;
  covered_by : string;
}

let classes : (string, entry) Hashtbl.t = Hashtbl.create 256
let shared_gaps = ref []

let declare name probe verdict code covered_by =
  Hashtbl.replace classes name { probe; verdict; code; covered_by }

(* run a command, capture trimmed stdout (stderr passes through) *)
let capture_stdout prog args =
  let outfile = Filename.temp_file "qocq-node" ".out" in
  let outfd =
    Unix.openfile outfile [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
  in
  let pid =
    Unix.create_process prog
      (Array.of_list (prog :: args))
      Unix.stdin outfd Unix.stderr
  in
  Unix.close outfd;
  ignore (Unix.waitpid [] pid);
  let content = H.read_file outfile in
  (try Sys.remove outfile with _ -> ());
  H.trim content

(* every double-quoted token in a block, in source order *)
let quoted_tokens block =
  let out = ref [] and k = ref 0 and go = ref true in
  while !go do
    match H.find_from "\"" block !k with
    | None -> go := false
    | Some a -> (
        match H.find_from "\"" block (a + 1) with
        | None -> failwith "quoted token is unterminated"
        | Some b ->
            out := H.sub block (a + 1) b :: !out;
            k := b + 1)
  done;
  List.rev !out

(* the accepted opcode list, read out of the classifier's grammar *)
let accepted_ops classify_path =
  let text = H.read_file classify_path in
  let i =
    match H.find_opt "let accepted_ops =" text with
    | Some i -> i
    | None -> failwith (classify_path ^ ": no accepted_ops list")
  in
  let j =
    match H.find_from "]" text i with
    | Some j -> j
    | None -> failwith (classify_path ^ ": accepted_ops list is unterminated")
  in
  quoted_tokens (H.sub text i j)

(* a probe path as given, or resolved under the corpus root *)
let probe_path corpus p =
  if H.has_prefix "/" p || Sys.file_exists p then p else corpus ^ "/" ^ p

(* the source text from an opener line up to the next top-level let *)
let source_region path opener =
  let text = H.read_file path in
  let i =
    match H.find_opt opener text with
    | Some i -> i
    | None -> failwith (path ^ ": no " ^ opener)
  in
  let j = H.find_from "\nlet " text (i + String.length opener) in
  H.sub text i (Option.value j ~default:(String.length text))

(* every ctx.<field> name the region reads, in source order, unique *)
let ctx_fields region =
  let out = ref [] in
  let i = ref (H.find_opt "ctx." region) in
  while !i <> None do
    let start = Option.get !i + 4 in
    let j = ref start in
    let n = String.length region in
    while
      !j < n
      &&
      let b = Char.code region.[!j] in
      (b >= 97 && b <= 122) || b = 95
    do
      incr j
    done;
    let name = H.sub region start !j in
    if not (name = "" || List.mem name !out) then out := name :: !out;
    i := H.find_from "ctx." region !j
  done;
  List.rev !out

(* every named opcode the literal walk matches on, in source order, unique *)
let opcode_arms region =
  let out = ref [] in
  let opener = "opcode = Ir.Other \"" in
  let i = ref (H.find_opt opener region) in
  while !i <> None do
    let start = Option.get !i + String.length opener in
    let j =
      match H.find_from "\"" region start with
      | Some j -> j
      | None -> String.length region
    in
    let name = H.sub region start j in
    if not (List.mem name !out) then out := name :: !out;
    i := H.find_from opener region (j + 1)
  done;
  List.rev !out

let contains_sub needle hay = H.contains needle hay
let any_present needles hay = List.exists (fun n -> H.contains n hay) needles

(* every alias spelling the shared table carries is an accepted spelling *)
let grammar_alias_pairs path =
  let text = H.read_file path in
  let i =
    match H.find_opt "let aliases =" text with
    | Some i -> i
    | None -> failwith (path ^ ": no aliases table")
  in
  let toks = quoted_tokens (H.sub_from text i) in
  let pairs = ref [] in
  let k = ref 0 in
  let arr = Array.of_list toks in
  while !k + 1 < Array.length arr do
    pairs := (arr.(!k), arr.(!k + 1)) :: !pairs;
    k := !k + 2
  done;
  List.rev !pairs

let run args =
  let corpus =
    match args with
    | c :: _ -> c
    | [] -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let qocq =
    match args with
    | _ :: q :: _ -> q
    | _ -> "_build/default/bin/main.exe"
  in

  (* expression classes: one per accepted opcode *)
  let op_probes =
    [ ("and", "test/fixtures/operators.qnt"); ("or", "test/fixtures/operators.qnt");
      ("not", "test/fixtures/operators.qnt");
      ("implies", "test/fixtures/operators.qnt");
      ("iff", "test/fixtures/operators.qnt"); ("eq", "test/fixtures/operators.qnt");
      ("neq", "test/fixtures/operators.qnt");
      ("assign", "test/fixtures/operators.qnt");
      ("actionAll", "test/fixtures/operators.qnt");
      ("actionAny", "test/fixtures/operators.qnt");
      ("iadd", "test/fixtures/operators.qnt");
      ("isub", "test/fixtures/operators.qnt");
      ("imul", "test/fixtures/operators.qnt");
      ("iuminus", "test/fixtures/operators.qnt");
      ("ilt", "test/fixtures/operators.qnt");
      ("ilte", "test/fixtures/operators.qnt");
      ("igt", "test/fixtures/operators.qnt");
      ("igte", "test/fixtures/operators.qnt");
      ("ite", "test/fixtures/operators.qnt");
      ("Set", "test/fixtures/set-bool.qnt");
      ("contains", "test/fixtures/membership-forms.qnt");
      ("in", "test/fixtures/membership-forms.qnt");
      ("get", "test/fixtures/map-record.qnt");
      ("set", "test/fixtures/map-record.qnt");
      ("field", "test/fixtures/map-record.qnt");
      ("Rec", "test/fixtures/map-record.qnt");
      ("with", "test/fixtures/rec-update.qnt");
      ("variant", "test/refusals/variant-payload.qnt");
      ("to", "test/refusals/universe-draw.qnt") ]
  in
  let op_aliases =
    [ ("add", "iadd"); ("sub", "isub"); ("mul", "imul"); ("ineg", "iuminus");
      ("neg", "iuminus"); ("lt", "ilt"); ("le", "ilte"); ("gt", "igt");
      ("ge", "igte"); ("inM", "in") ]
  in
  let refused_ops = [ ("variant", "R-CONSTRUCT"); ("to", "R-EXPR-UNIVERSE") ] in
  List.iter
    (fun op ->
      match List.assoc_opt op op_probes with
      | Some probe -> (
          match List.assoc_opt op refused_ops with
          | Some code -> declare ("expr-" ^ op) probe "refuse" code "-"
          | None -> declare ("expr-" ^ op) probe "emit" "-" "-")
      | None -> (
          match List.assoc_opt op op_aliases with
          | Some twin -> declare ("expr-" ^ op) "" "-" "-" twin
          | None -> declare ("expr-" ^ op) "" "-" "-" "-"))
    (accepted_ops "lib/classify.ml");

  (* declaration classes: section 5.1's rows *)
  declare "decl-module" "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  declare "decl-var" "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  declare "decl-action-init" "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  declare "decl-action-step" "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  declare "decl-action-named" "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  declare "decl-nondet-binding" "test/fixtures/drawn-init.qnt" "emit" "-" "-";
  declare "decl-invariant" "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  declare "decl-observation" "synthetic/observation-drive.qnt" "emit" "-" "-";
  declare "decl-val-bundle" "test/refusals/companion-target.qnt" "emit" "-" "-";
  declare "decl-val-plain" "test/refusals/unselected-val.qnt" "emit" "-" "-";
  declare "decl-pure-val-nullary" "test/fixtures/untyped-const.qnt" "emit" "-" "-";
  declare "decl-pure-def-nullary" "test/fixtures/drawn-init.qnt" "emit" "-" "-";
  declare "decl-pure-def-parameterised" "test/fixtures/pure-def-params.qnt" "emit" "-" "-";
  declare "decl-type-sum" "test/fixtures/bool-membership.qnt" "emit" "-" "-";
  declare "decl-type-record" "test/fixtures/map-record.qnt" "emit" "-" "-";
  declare "decl-type-str" "test/fixtures/str-const.qnt" "emit" "-" "-";
  declare "decl-plain-def" "test/refusals/plain-def.qnt" "refuse" "R-CONSTRUCT" "-";

  (* type classes: section 5.2's cases *)
  declare "type-int" "test/fixtures/operators.qnt" "emit" "-" "-";
  declare "type-bool" "test/fixtures/operators.qnt" "emit" "-" "-";
  declare "type-nullary-sum" "test/fixtures/bool-membership.qnt" "emit" "-" "-";
  declare "type-declared-set" "test/fixtures/set-bool.qnt" "emit" "-" "-";
  declare "type-map" "test/fixtures/map-record.qnt" "emit" "-" "-";
  declare "type-record" "test/fixtures/map-record.qnt" "emit" "-" "-";
  declare "type-closed-str" "test/fixtures/str-const.qnt" "emit" "-" "-";

  (* type-position classes: the 5.2 rows over every annotation position *)
  declare "type-map-key-int" "test/fixtures/map-record.qnt" "emit" "-" "-";
  declare "type-map-value-int" "test/fixtures/map-record.qnt" "emit" "-" "-";
  declare "type-map-key-bool" "test/fixtures/map-bool-key.qnt" "emit" "-" "-";
  declare "type-map-value-bool" "test/fixtures/map-bool-value.qnt" "emit" "-" "-";
  declare "type-map-key-sum" "test/fixtures/map-sum.qnt" "emit" "-" "-";
  declare "type-map-value-sum" "test/fixtures/map-sum.qnt" "emit" "-" "-";
  declare "type-map-key-str" "test/refusals/str-key-param.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-map-key-record" "test/refusals/map-record-key.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "type-map-value-str" "test/refusals/map-str-value.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "type-map-value-map" "test/refusals/map-nested.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "type-map-value-set" "test/refusals/map-set-value.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "type-map-key-set" "test/refusals/map-set-key.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "type-str-state-var-closed" "test/fixtures/str-const.qnt" "emit" "-" "-";
  declare "type-str-parameter-closed" "test/fixtures/str-param-lit.qnt" "emit" "-" "-";
  declare "type-str-parameter-open" "test/refusals/str-parameter.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-str-record-field-closed" "test/fixtures/str-field-lit.qnt" "emit" "-" "-";
  declare "type-str-record-field-open" "test/refusals/str-record-field.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-str-set-element-closed" "test/fixtures/str-set-lit.qnt" "emit" "-" "-";
  declare "type-str-set-element-open" "test/refusals/set-of-str.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-str-map-value-open" "test/refusals/map-str-value-open.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-str-parameter-label-only" "test/refusals/str-label-only.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-str-record-field-label-only" "test/refusals/str-label-field.qnt" "refuse" "R-TYPE-STR-OPEN" "-";
  declare "type-map-declared-body" "test/fixtures/rec-map.qnt" "emit" "-" "-";

  (* construction-site classes *)
  declare "construct-site-ite-branches" "test/fixtures/if-record-branches.qnt" "emit" "-" "-";
  declare "construct-site-with-operand" "test/fixtures/with-record-literal.qnt" "emit" "-" "-";
  declare "construct-site-call-argument" "test/fixtures/record-arg-order.qnt" "emit" "-" "-";
  declare "construct-site-call-argument-shared-body" "test/fixtures/duplicate-record.qnt" "emit" "-" "-";
  declare "construct-site-set-element" "test/fixtures/declared-set-var.qnt" "emit" "-" "-";
  declare "construct-site-set-argument" "test/fixtures/declared-set-arg.qnt" "emit" "-" "-";
  declare "construct-site-draw-element" "test/fixtures/declared-set-draw.qnt" "emit" "-" "-";
  declare "construct-site-record-field-set" "test/refusals/partial-record.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "construct-site-record-unknown-field" "test/refusals/unknown-field.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "construct-site-record-field-type" "test/refusals/wrong-field-type.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "construct-site-draw-unresolved" "test/refusals/unresolved-draw.qnt" "refuse" "R-CONSTRUCT" "-";
  declare "canonical-record-body" "test/fixtures/canonical-record.qnt" "emit" "-" "-";

  (* construct classes: section 5.6's rows *)
  declare "construct-run" "test/refusals/run.qnt" "emit" "-" "-";
  declare "construct-val-set" "test/refusals/prop-value.qnt" "emit" "-" "-";
  declare "construct-val-unselected" "test/refusals/unselected-val.qnt" "emit" "-" "-";

  (* emitter-path classes: the emitter's own collection and label walks *)
  let map_source_probes =
    [ ("vars", ("test/refusals/map-var.qnt", "refuse", "R-CONSTRUCT"));
      ("consts", ("test/refusals/map-const.qnt", "refuse", "R-CONSTRUCT"));
      ("funcs", ("test/fixtures/map-record.qnt", "emit", "-"));
      ("types", ("test/fixtures/rec-map.qnt", "emit", "-")) ]
  in
  List.iter
    (fun src ->
      match List.assoc_opt src map_source_probes with
      | Some (p0, p1, p2) -> declare ("emit-map-source-" ^ src) p0 p1 p2 "-"
      | None -> declare ("emit-map-source-" ^ src) "" "-" "-" "-")
    (ctx_fields (source_region "lib/emit.ml" "let map_types ctx ="));
  let literal_arm_probes =
    [ ("variant", ("test/refusals/variant-payload.qnt", "refuse", "R-CONSTRUCT"));
      ("Rec", ("test/fixtures/str-field-lit.qnt", "emit", "-"));
      ("field", ("test/refusals/str-label-field.qnt", "refuse", "R-TYPE-STR-OPEN"));
      ("with", ("test/refusals/str-label-only.qnt", "refuse", "R-TYPE-STR-OPEN")) ]
  in
  List.iter
    (fun arm ->
      match List.assoc_opt arm literal_arm_probes with
      | Some (p0, p1, p2) -> declare ("emit-literal-arm-" ^ arm) p0 p1 p2 "-"
      | None -> declare ("emit-literal-arm-" ^ arm) "" "-" "-" "-")
    (opcode_arms (source_region "lib/strlits.ml" "let rec literals_in"));

  (* shared-fact enforcement: the facts both components consume *)
  let classify_src = H.read_file "lib/classify.ml" in
  let emit_src = H.read_file "lib/emit.ml" in
  let shared_fact name classify_ref emit_ref classify_forbidden emit_forbidden
      probe verdict code covered =
    let row_name = "shared-fact-" ^ name in
    let ok =
      contains_sub classify_ref classify_src
      && contains_sub emit_ref emit_src
      && (not (any_present classify_forbidden classify_src))
      && not (any_present emit_forbidden emit_src)
    in
    declare row_name probe verdict code covered;
    if not ok then shared_gaps := !shared_gaps @ [ row_name ]
  in
  shared_fact "strlit-value-set" "Strlits.closed_present" "Strlits.literals_in"
    [ "let rec literals_in" ] [ "let rec literals_in" ]
    "test/fixtures/str-field-lit.qnt" "emit" "-" "-";
  shared_fact "decl-lookup" "Grammar.decl_by_name" "Grammar.decl_by_name"
    [ "let decl_by_name " ] [ "let decl_by_name " ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "action-name" "Grammar.is_action_named" "Grammar.is_action_named"
    [ "let is_action_named " ] [ "let is_action_named " ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "body-elements" "Grammar.body_elements" "Grammar.body_elements"
    [ "let body_elements"; "let rec strip_lets" ]
    [ "match strip_lets body with"; "let rec strip_lets" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "assignment-shape" "Grammar.is_assignment" "Grammar.is_assignment"
    [ "let is_assignment" ] [ "opcode = Ir.Assign; _ -> false" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "assign-pair" "Grammar.assign_pair" "Grammar.assign_pair"
    [ "opcode = Ir.Assign; args = [ Ir.Name" ]
    [ "opcode = Ir.Assign; args = [ Ir.Name" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "body-elements" "Grammar.body_elements" "Grammar.body_elements"
    [ "let body_elements" ] [ "match strip_lets body with" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "membership-order" "Grammar.membership_operands"
    "Grammar.membership_operands"
    [ "Ir.Other \"contains\", [ s; x ]"; "Ir.Other \"in\", [ x; s ]" ]
    [ "Ir.Other \"contains\", [ s; x ]"; "Ir.Other \"in\", [ x; s ]" ]
    "test/fixtures/membership-forms.qnt" "emit" "-" "-";
  shared_fact "membership-spellings" "Grammar.is_membership_op"
    "Grammar.is_membership_op"
    [ "Some (\"in\" | \"contains\"" ] [ "\"contains\" | \"in\" | \"inM\"" ]
    "test/fixtures/membership-forms.qnt" "emit" "-" "-";
  shared_fact "type-body" "Grammar.resolve_body" "Grammar.resolve_body"
    [ "List.assoc_opt name env.tys" ]
    [ "Option.value (Grammar.type_body types name)" ]
    "test/fixtures/rec-map.qnt" "emit" "-" "-";
  shared_fact "type-resolve" "Grammar.resolve_deep" "Grammar.resolve_body"
    [ "let rec go fuel t"; "go 16 t" ]
    [ "TConst name -> Option.value (Grammar.type_body types name)" ]
    "test/refusals/deep-alias.qnt" "refuse" "R-TYPE-SET-ELEM" "-";
  shared_fact "opcode-alias" "Grammar.canonical" "Grammar.canonical" []
    [ "Ir.Other \"add\""; "Ir.Other \"sub\""; "Ir.Other \"mul\"";
      "Ir.Other \"ineg\""; "Ir.Other \"neg\""; "Ir.Other \"lt\""; "Ir.Other \"le\"";
      "Ir.Other \"gt\""; "Ir.Other \"ge\""; "Ir.Other \"inM\"" ]
    "" "-" "-" "expr-iadd";
  shared_fact "int-ops" "Grammar.int_ops" "Grammar.int_ops"
    [ "[ \"iadd\"; \"isub\"; \"imul\"; \"iuminus\" ]" ]
    [ "[ \"iadd\"; \"isub\"; \"imul\"; \"iuminus\" ]" ]
    "test/fixtures/operators.qnt" "emit" "-" "-";
  shared_fact "bool-ops" "Grammar.bool_ops" "Grammar.bool_ops"
    [ "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"length\" ]";
      "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"subseteq\"; \"oneOf\" ]" ]
    [ "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"length\" ]";
      "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"subseteq\"; \"oneOf\" ]" ]
    "test/fixtures/operators.qnt" "emit" "-" "-";
  shared_fact "cmp-ops" "Grammar.cmp_ops" "Grammar.bool_ops"
    [ "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\" ]" ]
    [ "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\" ]" ]
    "test/fixtures/operators.qnt" "emit" "-" "-";
  shared_fact "state-var" "Grammar.is_state_var" "Grammar.is_state_var"
    [ "d.Ir.kind = Ir.Var" ] [ "| Ir.Var, Some" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "bundle-name" "Grammar.bundle_name" "Grammar.bundle_name"
    [ "\"inv\"" ] [ "\"inv\"" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";
  shared_fact "phase-names" "Grammar.init_name" "Grammar.init_name"
    [ "\"init\""; "\"step\"" ] [ "\"init\""; "\"step\"" ]
    "test/fixtures/invariant-basics.qnt" "emit" "-" "-";

  (* the grammar module keeps the single alias derivation *)
  let grammar_src = H.read_file "lib/grammar.ml" in
  if not (contains_sub "List.assoc_opt op aliases" grammar_src) then
    shared_gaps := !shared_gaps @ [ "shared-fact-opcode-alias-derived" ];

  (* every accepted alias spelling must be in the classifier's accept list *)
  let accepted = accepted_ops "lib/classify.ml" in
  List.iter
    (fun (a, b) ->
      List.iter
        (fun spelling ->
          if not (List.mem spelling accepted) then
            shared_gaps :=
              !shared_gaps @ [ "shared-fact-opcode-alias-spelling-" ^ spelling ])
        [ a; b ])
    (grammar_alias_pairs "lib/grammar.ml");

  (* ---- the run ---- *)
  let cache : (string, string list) Hashtbl.t = Hashtbl.create 128 in
  let cells path =
    let full = probe_path corpus path in
    match Hashtbl.find_opt cache full with
    | Some got -> got
    | None ->
        let out = capture_stdout qocq [ "report"; full ] in
        let got = H.split "\t" (H.trim out) in
        Hashtbl.replace cache full got;
        got
  in
  let failures = ref [] in
  let gaps = ref !shared_gaps in
  let rows = ref [ "class\tprobe\tverdict\tcode\tresult" ] in
  let names =
    List.sort String.compare (Hashtbl.fold (fun k _ acc -> k :: acc) classes [])
  in
  List.iter
    (fun name ->
      let e = Hashtbl.find classes name in
      if not (e.covered_by = "" || e.covered_by = "-") then
        rows :=
          !rows
          @ [ name ^ "\t" ^ "-" ^ "-" ^ "-" ^ "\tcovered-by " ^ e.covered_by ]
      else if e.probe = "" then begin
        gaps := !gaps @ [ name ];
        rows := !rows @ [ name ^ "\t-" ^ "-" ^ "-" ^ "\tgap" ]
      end
      else begin
        let got = cells e.probe in
        let verdict = List.nth got 1 in
        let code = List.nth got 2 in
        let ok = verdict = e.verdict && code = e.code in
        if not ok then
          failures :=
            !failures
            @ [ name ^ " expected " ^ e.verdict ^ "/" ^ e.code ^ " got " ^ verdict
                ^ "/" ^ code ];
        rows :=
          !rows
          @ [ name ^ "\t" ^ e.probe ^ "\t" ^ verdict ^ "\t" ^ code ^ "\t"
              ^ (if ok then "pass" else "fail") ]
      end)
    names;
  H.write_file "node-classes.tsv" (H.join !rows "\n" ^ "\n");
  let total = Hashtbl.length classes in
  let covered =
    List.length
      (List.filter
         (fun (_, e) ->
           e.probe <> "" || not (e.covered_by = "" || e.covered_by = "-"))
         (Hashtbl.fold (fun k v acc -> (k, v) :: acc) classes []))
  in
  Printf.printf "NODE-CLASSES total=%d covered=%d gaps=%d\n" total covered
    (List.length !gaps);
  List.iter (fun g -> Printf.printf "NODE-CLASS-GAP %s\n" g) !gaps;
  if !failures = [] && !gaps = [] then begin
    print_string "RESULT: pass\n";
    print_string "END-MARKER-NODE-CLASSES pass\n";
    0
  end
  else begin
    List.iter (fun f -> Printf.printf "NODE-CLASS-FAIL %s\n" f) !failures;
    print_string "RESULT: fail\n";
    print_string "END-MARKER-NODE-CLASSES fail\n";
    1
  end
