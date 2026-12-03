(* Qocq driver: the emit, check and classify commands.
   Licence: AGPL-3.0-or-later.
   Why: one place that turns a classification and a routing into the artefact
   set of section 7. See sections 7.1 to 7.3. *)

type opts = {
  out : string option;
  check : bool;
  quiet : bool;
  strengthen : string option;
  names : string list;  (* the spec path, then the command-line property names *)
  quint : string option;
}

let default_opts =
  { out = None; check = false; quiet = false; strengthen = None; names = []; quint = None }

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let read_file path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      really_input_string ic (in_channel_length ic))

(* Every emitted file is normalised: LF only, no trailing whitespace, exactly
   one trailing newline (section 7.2). *)
let normalise text =
  let strip line =
    let n = ref (String.length line) in
    while !n > 0 && (line.[!n - 1] = ' ' || line.[!n - 1] = '\t' || line.[!n - 1] = '\r') do
      decr n
    done;
    String.sub line 0 !n
  in
  let lines = List.map strip (String.split_on_char '\n' text) in
  let rec drop_trailing = function "" :: rest -> drop_trailing rest | xs -> xs in
  let lines = List.rev (drop_trailing (List.rev lines)) in
  String.concat "\n" lines ^ "\n"

(* The hashed unit: comments removed, whitespace collapsed, trimmed. A comment
   is not semantics (section 7.2), so a comment edit inside a statement leaves
   the pin unchanged and is caught by the byte-exact gate alone. *)
let strip_comments text =
  let n = String.length text in
  let buf = Buffer.create n in
  let rec go i depth in_string =
    if i >= n then ()
    else if in_string then begin
      Buffer.add_char buf text.[i];
      if text.[i] = '\\' && i + 1 < n then begin
        Buffer.add_char buf text.[i + 1];
        go (i + 2) depth true
      end
      else if text.[i] = '"' then go (i + 1) depth false
      else go (i + 1) depth true
    end
    else if i + 1 < n && text.[i] = '(' && text.[i + 1] = '*' then go (i + 2) (depth + 1) false
    else if depth > 0 && i + 1 < n && text.[i] = '*' && text.[i + 1] = ')' then
      go (i + 2) (depth - 1) false
    else if depth > 0 then begin
      if text.[i] = ' ' || text.[i] = '\n' || text.[i] = '\t' || text.[i] = '\r' then
        Buffer.add_char buf ' ';
      go (i + 1) depth false
    end
    else begin
      Buffer.add_char buf text.[i];
      if text.[i] = '"' then go (i + 1) depth true else go (i + 1) depth false
    end
  in
  go 0 0 false;
  Buffer.contents buf

let hash_statement text =
  let text = strip_comments text in
  let is_space c = c = ' ' || c = '\n' || c = '\t' || c = '\r' in
  let buf = Buffer.create (String.length text) in
  let pending_space = ref false in
  String.iter
    (fun c ->
      if is_space c then pending_space := Buffer.length buf > 0
      else begin
        if !pending_space then Buffer.add_char buf ' ';
        pending_space := false;
        Buffer.add_char buf c
      end)
    text;
  Sha256.digest_bytes (Buffer.contents buf)

let artefacts_dir opts spec_path =
  match opts.out with Some dir -> dir | None -> Filename.dirname spec_path

let artefact_path dir stem suffix = Filename.concat dir (stem ^ suffix)

let comma_join xs = if xs = [] then None else Some (String.concat "," xs)

let ensure_dir dir = if not (Sys.file_exists dir) then Unix.mkdir dir 0o755

let sha256_file path = Sha256.digest_bytes (read_file path)

let report_line ~path ~verdict ~code ~detail ~constructs ~obligations ~artefacts ~unresolved ~selection =
  let cell = function None -> "-" | Some "" -> "-" | Some s -> s in
  String.concat "\t"
    [ path; verdict; cell code; cell detail; cell constructs; string_of_int obligations;
      cell artefacts; cell unresolved; cell selection ]

(* Statement blocks in an emitted file: a Lemma or Theorem line through its
   terminating full stop. *)
let starts_statement trimmed =
  (String.length trimmed > 6 && String.sub trimmed 0 6 = "Lemma ")
  || (String.length trimmed > 8 && String.sub trimmed 0 8 = "Theorem ")

let ends_statement trimmed =
  String.length trimmed > 0 && trimmed.[String.length trimmed - 1] = '.'

let statement_name text =
  match String.split_on_char ' ' text with _ :: name :: _ -> name | _ -> ""

let statements_of text =
  let rec build acc current = function
    | [] -> (
        match current with
        | None -> List.rev acc
        | Some s -> List.rev ((statement_name s, s) :: acc))
    | line :: rest ->
        let trimmed = String.trim line in
        (match (current, starts_statement trimmed) with
        | None, true ->
            if ends_statement trimmed then
              build ((statement_name trimmed, trimmed) :: acc) None rest
            else build acc (Some trimmed) rest
        | Some cur, _ ->
            let joined = cur ^ " " ^ trimmed in
            if ends_statement trimmed then
              build ((statement_name joined, joined) :: acc) None rest
            else build acc (Some joined) rest
        | None, false -> build acc None rest)
  in
  build [] None (String.split_on_char '\n' text)

let read_opt path = try Some (read_file path) with Sys_error _ -> None

(* Clauses whose every referenced name the target provides; the rest are
   reported in the unresolved cell and contribute nothing (6.3). The invariant
   name is carried raw; the emitter prefixes st_ inside the escape closure, so
   two clause names can settle to distinct spellings. *)
let companion_clauses target_decls (companion : Spec.loaded) =
  let provided = List.map (fun (d : Ir.declaration) -> d.Ir.name) target_decls in
  let decls = Spec.source_declarations companion.Spec.program in
  let invariants =
    List.filter (fun (d : Ir.declaration) -> d.Ir.qualifier = Some Ir.Invariant) decls
  in
  List.fold_left
    (fun (oks, unresolved) (d : Ir.declaration) ->
      match d.Ir.body with
      | None -> (oks, unresolved)
      | Some body ->
          let names = Classify.names_in body in
          if List.for_all (fun n -> List.mem n provided) names then
            ((d.Ir.name, body) :: oks, unresolved)
          else (oks, unresolved @ [ d.Ir.name ]))
    ([], []) invariants
  |> fun (oks, unresolved) -> (List.rev oks, unresolved)

let known_property decls name =
  match Grammar.decl_by_name decls name with Some d -> Classify.carrier d | None -> false

(* ---- the strengthening companion (section 6.3) --------------------- *)

let companion_module_name loaded =
  match Spec.entry_module loaded.Spec.program with
  | Some m -> m.Ir.module_name
  | None -> ""

(* The section 5 exemption: one module, one import of the target, and
   invariant declarations only. Every import must name the target module: a
   companion that imports a second module is outside the exemption, so
   `R-MODULE` is reported on the offending import. Returns [Ok ()]
   or the offending detail. *)
let import_names_target ~target_module (d : Ir.declaration) =
  match d.Ir.kind with
  | Ir.NonSubject (Ir.Import { proto_name; qualified_name; _ }) ->
      (match proto_name with Some n -> n = target_module | None -> false)
      || (match qualified_name with Some n -> n = target_module | None -> false)
  | _ -> false

let import_label (d : Ir.declaration) =
  match d.Ir.kind with
  | Ir.NonSubject (Ir.Import { proto_name; qualified_name; _ }) -> (
      match (proto_name, qualified_name) with
      | Some n, _ | None, Some n -> n
      | None, None -> "?")
  | _ -> "?"

let validate_companion ~target_module (companion : Spec.loaded) =
  let program = companion.Spec.program in
  match Spec.entry_module program with
  | None -> Error "companion has no entry module"
  | Some m ->
      let bad_decl =
        List.find_opt
          (fun (d : Ir.declaration) ->
            match (d.Ir.kind, d.Ir.qualifier) with
            | Ir.NonSubject (Ir.Import _), _ -> false
            | Ir.Def, Some Ir.Invariant -> false
            | _ -> true)
          m.Ir.declarations
      in
      let foreign_import =
        List.find_opt
          (fun (d : Ir.declaration) ->
            match d.Ir.kind with
            | Ir.NonSubject (Ir.Import _) -> not (import_names_target ~target_module d)
            | _ -> false)
          m.Ir.declarations
      in
      let imports_target =
        List.exists (fun d -> import_names_target ~target_module d) m.Ir.declarations
      in
      let own_modules = List.filter (Ir.is_entry_module program) program.modules in
      if List.length own_modules <> 1 then Error "companion declares more than one module"
      else if not imports_target then Error "companion does not import the target module"
      else (
        match (bad_decl, foreign_import) with
        | Some d, _ | None, Some d ->
            let text =
              match d.Ir.kind with
              | Ir.NonSubject (Ir.Import _) ->
                  Printf.sprintf "import %s at %s:%d:%d" (import_label d)
                    companion.Spec.path
                    (d.Ir.decl_span.Ir.start_pos.Ir.line + 1)
                    (d.Ir.decl_span.Ir.start_pos.Ir.column + 1)
              | _ ->
                  Classify.offender_text (Classify.offender_of_decl d) companion.Spec.path
            in
            Error text
        | None, None -> Ok ())

(* ---- emit --------------------------------------------------------------- *)

let emit_files ?(clauses = []) ?(unresolved = []) opts loaded result =
  let spec_path = loaded.Spec.path in
  let decls = Spec.source_declarations loaded.Spec.program in
  let stem = Emit.stem_of_path spec_path in
  let dir = artefacts_dir opts spec_path in
  ensure_dir dir;
  match result.Classify.verdict with
  | Classify.Refuse ->
      let line =
        report_line ~path:spec_path ~verdict:"refuse" ~code:result.Classify.code
          ~detail:result.Classify.detail
          ~constructs:(comma_join result.Classify.constructs)
          ~obligations:0 ~artefacts:None ~unresolved:(comma_join unresolved)
          ~selection:(comma_join result.Classify.selection)
      in
      write_file (artefact_path dir stem ".report") (normalise line);
      if not opts.quiet then Printf.printf "%s\n" line;
      Ok ("report", line)
  | Classify.Emit ->
      let ctx =
        Emit.make_ctx ~path:spec_path ~selection:result.Classify.selected ~clauses loaded
          decls
      in
      if not opts.quiet then
        Printf.eprintf "qocq: emit %s: proof search running (minutes per entry)\n" stem;
      let routes = List.map (fun (n, _) -> (n, Prove.route ctx n)) ctx.Emit.properties in
      if Sys.getenv_opt "QOCQ_DEBUG" <> None then
        List.iter
          (fun (n, a) ->
            Printf.eprintf "DEBUG route %s = %s\n" n
              (match a.Prove.shape with
              | Prove.A -> "A" | Prove.B -> "B" | Prove.Refutation -> "refutation"
              | Prove.Obligation -> "obligation" | Prove.Observation -> "observation"))
          routes;
      let proved = List.filter (fun (_, a) -> a.Prove.shape <> Prove.Obligation) routes in
      let obligations = List.filter (fun (_, a) -> a.Prove.shape = Prove.Obligation) routes in
      let proved_names = List.map fst proved in
      let obl_names = List.map fst obligations in
      let selection = match comma_join result.Classify.selection with None -> "-" | Some s -> s in
      let header kind =
        let companion =
          match opts.strengthen with
          | Some c -> Printf.sprintf "companion %s sha256 %s" c (sha256_file c)
          | None -> "companion -"
        in
        Printf.sprintf
          "(* Generated by qocq %s. Licence: AGPL-3.0-or-later.\n\
          \   spec %s sha256 %s\n   %s\n   Selection: %s\n   Stem: %s\n\
          \   Artefact: %s%s *)\n\n"
          Qocq.version spec_path (sha256_file spec_path) companion selection stem stem kind
      in
      let proved_text =
        header ".v" ^ Emit.prelude ~only:proved_names ctx
        ^ String.concat "" (List.map (fun (_, a) -> a.Prove.block) proved)
      in
      write_file (artefact_path dir stem ".v") (normalise proved_text);
      let has_obligations = obligations <> [] in
      if has_obligations then begin
        let obl_text =
          header ".obligations.v" ^ Emit.prelude ~only:obl_names ctx
          ^ String.concat "" (List.map (fun (_, a) -> a.Prove.obligation_block) obligations)
        in
        write_file (artefact_path dir stem ".obligations.v") (normalise obl_text)
      end;
      (* The proved statements in source order, then the
         obligations in source order. *)
      let pins =
        List.map
          (fun (_, a) ->
            Printf.sprintf "%s %s" (statement_name a.Prove.statement)
              (hash_statement a.Prove.statement))
          (proved @ obligations)
      in
      write_file (artefact_path dir stem ".pin") (normalise (String.concat "\n" pins));
      let artefacts = "v" ^ (if has_obligations then ",obligations.v" else "") ^ ",pin" in
      let line =
        report_line ~path:spec_path ~verdict:"emit" ~code:None ~detail:None
          ~constructs:(comma_join result.Classify.constructs)
          ~obligations:(List.length obligations) ~artefacts:(Some artefacts)
          ~unresolved:(comma_join unresolved) ~selection:(comma_join result.Classify.selection)
      in
      write_file (artefact_path dir stem ".report") (normalise line);
      if not opts.quiet then Printf.printf "%s\n" line;
      Ok ("emit", line)

let run_emit opts =
  match Spec.load ?quint:opts.quint (List.hd opts.names) with
  | Error msg ->
      Printf.eprintf "qocq: %s\n" msg;
      2
  | Ok loaded ->
      let decls = Spec.source_declarations loaded.Spec.program in
      let property_names = List.tl opts.names in
      let unknown = List.filter (fun n -> not (known_property decls n)) property_names in
      let companion =
        match opts.strengthen with
        | None -> Ok None
        | Some path ->
            if not (Sys.file_exists path) then Error ("R-COMPANION-MISSING", path)
            else (
              match Spec.load ?quint:opts.quint path with
              | Error msg -> Error ("R-COMPANION-MISSING", msg)
              | Ok c -> (
                  match validate_companion ~target_module:(companion_module_name loaded) c with
                  | Ok () -> Ok (Some c)
                  | Error detail -> Error ("R-MODULE", detail)))
      in
      (match companion with
      | Error (code, detail) ->
          let stem = Emit.stem_of_path loaded.Spec.path in
          let dir = artefacts_dir opts loaded.Spec.path in
          ensure_dir dir;
          let line =
            report_line ~path:loaded.Spec.path ~verdict:"refuse" ~code:(Some code)
              ~detail:(Some detail) ~constructs:(comma_join []) ~obligations:0
              ~artefacts:None ~unresolved:None ~selection:(comma_join property_names)
          in
          write_file (artefact_path dir stem ".report") (normalise line);
          if not opts.quiet then begin
            print_endline line;
            print_endline "END-MARKER-QOCQ-EMIT refused"
          end;
          0
      | Ok companion_opt ->
          let clauses, unresolved =
            match companion_opt with
            | Some c -> companion_clauses decls c
            | None -> ([], [])
          in
          if unknown <> [] then begin
            Printf.printf "qocq: EMIT-UNKNOWN-PROPERTY %s\n" (String.concat "," unknown);
            1
          end
          else
            let result = Classify.classify ~names:property_names loaded in
            (try
               match emit_files ~clauses ~unresolved opts loaded result with
               | Ok ("emit", _) ->
                   if not opts.quiet then print_endline "END-MARKER-QOCQ-EMIT emitted";
                   0
               | Ok _ ->
                   if not opts.quiet then print_endline "END-MARKER-QOCQ-EMIT refused";
                   0
               | Error msg ->
                   Printf.eprintf "qocq: %s\n" msg;
                   1
             with
             | Prove.Toolchain_error msg ->
               Printf.eprintf "qocq: %s\n" msg;
               2
             | Emit.Escape_unsettled msg ->
               Printf.eprintf "qocq: %s\n" msg;
               2
             | Emit.Unresolved what ->
               Printf.eprintf "qocq: unresolved type at %s\n" what;
               2))

(* ---- pin gate ----------------------------------------------------------- *)

let is_pinned_shape_name name =
  List.exists (fun suffix -> Filename.check_suffix name suffix)
    [ "_reachable"; "_refuted"; "_holds"; "_obligation" ]

let check_pins ~dir ~stem =
  let v_text = read_opt (artefact_path dir stem ".v") in
  let obl_text = read_opt (artefact_path dir stem ".obligations.v") in
  let pin_text = read_opt (artefact_path dir stem ".pin") in
  let all_text =
    match (v_text, obl_text) with
    | Some a, Some b -> Some (a ^ "\n" ^ b)
    | Some a, None | None, Some a -> Some a
    | None, None -> None
  in
  let expected =
    match all_text with
    | Some text -> statements_of text |> List.map fst |> List.filter is_pinned_shape_name
    | None -> []
  in
  if Sys.getenv_opt "QOCQ_DEBUG" <> None then
    Printf.eprintf "PIN debug expected=%d v=%b obl=%b pin=%b\n" (List.length expected)
      (v_text <> None) (obl_text <> None) (pin_text <> None);
  match (all_text, pin_text) with
  | Some text, Some pin_text ->
      let pinned =
        String.split_on_char '\n' pin_text
        |> List.filter (fun l -> l <> "")
        |> List.filter_map (fun l ->
               match String.split_on_char ' ' l with
               | [ name; hash ] -> Some (name, hash)
               | _ -> None)
      in
      let statements = statements_of text in
      let failures = ref [] in
      List.iter
        (fun name ->
          match List.assoc_opt name pinned with
          | None -> failures := Printf.sprintf "PIN-MISSING %s" name :: !failures
          | Some hash -> (
              match List.assoc_opt name statements with
              | None -> failures := Printf.sprintf "PIN-STATEMENT-MOVED %s" name :: !failures
              | Some statement ->
                  let actual = hash_statement statement in
                  if Sys.getenv_opt "QOCQ_DEBUG" <> None then
                    Printf.eprintf "PIN cmp %s pinned=%s actual=%s\n" name hash actual;
                  if actual <> hash then
                    failures := Printf.sprintf "PIN-STATEMENT-MOVED %s" name :: !failures))
        expected;
      List.rev !failures
  | None, _ | _, None -> (
      match expected with
      | [] -> []
      | name :: _ -> [ Printf.sprintf "PIN-MISSING %s" name ])

let compare_artefacts ~dir ~regen_dir ~stem =
  let files = [ ".v"; ".obligations.v"; ".pin"; ".report" ] in
  List.filter_map
    (fun suffix ->
      let committed = read_opt (artefact_path dir stem suffix) in
      let regenerated = read_opt (artefact_path regen_dir stem suffix) in
      match (committed, regenerated) with
      | None, None -> None
      | Some a, Some b -> if a = b then None else Some (stem ^ suffix)
      | _ -> Some (stem ^ suffix))
    files

let run_check opts =
  match Spec.load ?quint:opts.quint (List.hd opts.names) with
  | Error msg ->
      Printf.eprintf "qocq: %s\n" msg;
      2
  | Ok loaded ->
      let decls = Spec.source_declarations loaded.Spec.program in
      let property_names = List.tl opts.names in
      let companion =
        match opts.strengthen with
        | None -> Ok None
        | Some path ->
            if not (Sys.file_exists path) then Error "R-COMPANION-MISSING"
            else (
              match Spec.load ?quint:opts.quint path with
              | Error _ -> Error "R-COMPANION-MISSING"
              | Ok c -> (
                  match validate_companion ~target_module:(companion_module_name loaded) c with
                  | Ok () -> Ok (Some c)
                  | Error _ -> Error "R-MODULE"))
      in
      (match companion with
      | Error code ->
          print_endline code;
          1
      | Ok companion_opt ->
      let clauses, unresolved =
        match companion_opt with Some c -> companion_clauses decls c | None -> ([], [])
      in
      let unknown = List.filter (fun n -> not (known_property decls n)) property_names in
      if unknown <> [] then begin
        Printf.printf "EMIT-UNKNOWN-PROPERTY %s\n" (String.concat "," unknown);
        1
      end
      else
        let result = Classify.classify ~names:property_names loaded in
        let stem = Emit.stem_of_path loaded.Spec.path in
        let dir = artefacts_dir opts loaded.Spec.path in
        let early_pin_failures =
          match result.Classify.verdict with
          | Classify.Emit -> check_pins ~dir ~stem
          | Classify.Refuse -> []
        in
        if early_pin_failures <> [] then begin
          List.iter print_endline early_pin_failures;
          1
        end
        else
        let regen_dir = Filename.temp_file "qocq-regen-" "" in
        Sys.remove regen_dir;
        Unix.mkdir regen_dir 0o700;
        let regen =
          try
            emit_files ~clauses ~unresolved { opts with out = Some regen_dir; quiet = true }
              loaded result
          with
          | Prove.Toolchain_error msg -> Error msg
          | Emit.Unresolved what -> Error ("unresolved type at " ^ what)
        in
        let pin_failures =
          match result.Classify.verdict with
          | Classify.Emit -> check_pins ~dir ~stem
          | Classify.Refuse -> []
        in
        let drifted = compare_artefacts ~dir ~regen_dir ~stem in
        let failures =
          pin_failures @ List.map (fun f -> Printf.sprintf "DRIFT %s" f) drifted
        in
        List.iter
          (fun suffix -> try Sys.remove (artefact_path regen_dir stem suffix) with Sys_error _ -> ())
          [ ".v"; ".obligations.v"; ".pin"; ".report" ];
        (try Unix.rmdir regen_dir with Unix.Unix_error _ -> ());
        (match regen with
        | Error msg ->
            Printf.eprintf "qocq: %s\n" msg;
            2
        | Ok _ ->
            if failures = [] then begin
              print_endline "END-MARKER-DRIFT clean";
              0
            end
            else begin
              List.iter print_endline failures;
              1
            end))

(* ---- classify and report ------------------------------------------------ *)

let run_classify opts =
  match Spec.load ?quint:opts.quint (List.hd opts.names) with
  | Error msg ->
      Printf.eprintf "qocq: %s\n" msg;
      2
  | Ok loaded ->
      let property_names = List.tl opts.names in
      let r = Classify.classify ~names:property_names loaded in
      let verdict = match r.Classify.verdict with Classify.Emit -> "emit" | Classify.Refuse -> "refuse" in
      Printf.printf "%s\t%s\t%s\t%d\n" loaded.Spec.path verdict
        (match r.Classify.code with None -> "-" | Some c -> c)
        r.Classify.properties;
      0

(* The report line for an entry, written nowhere: the fixture gate reads it. *)
let run_report opts =
  match Spec.load ?quint:opts.quint (List.hd opts.names) with
  | Error msg ->
      Printf.eprintf "qocq: %s\n" msg;
      2
  | Ok loaded ->
      let property_names = List.tl opts.names in
      let r = Classify.classify ~names:property_names loaded in
      let verdict = match r.Classify.verdict with Classify.Emit -> "emit" | Classify.Refuse -> "refuse" in
      print_endline
        (report_line ~path:loaded.Spec.path ~verdict ~code:r.Classify.code
           ~detail:r.Classify.detail ~constructs:(comma_join r.Classify.constructs)
           ~obligations:0 ~artefacts:None ~unresolved:None
           ~selection:(comma_join r.Classify.selection));
      0
