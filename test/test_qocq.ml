(* Qocq scaffold and emitter cells. Licence: AGPL-3.0-or-later.
   Why: day-one green tests pinning the requirements document to the code,
   plus the vendored decoder's smoke cells and the classification counts. *)

open Qocq_lib

let failures = ref 0

let check name predicate =
  if predicate then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    if i + ln > lh then false
    else if String.sub hay i ln = needle then true
    else go (i + 1)
  in
  ln = 0 || go 0

let corpus_root () =
  match Sys.getenv_opt "CORPUS_ROOT" with
  | Some p -> p
  | None -> failwith "CORPUS_ROOT is not set (the quint corpus root)"

let () =
  check "version is 0.1.0" (Qocq.version = "0.1.0");
  check "twenty-one refusal codes" (List.length Qocq.refusal_codes = 21);
  check "fifteen ranked entry codes" (List.length Qocq.entry_codes = 15);
  check "three construct codes" (List.length Qocq.construct_codes = 3);
  check "three gate codes" (List.length Qocq.gate_codes = 3);
  check "rank of R-TEMPORAL is 1" (Qocq.rank "R-TEMPORAL" = Some 1);
  check "rank of R-CONSTRUCT is 14" (Qocq.rank "R-CONSTRUCT" = Some 14);
  check "a gate code is unranked" (Qocq.rank "PIN-MISSING" = None);
  let req =
    match Array.to_list Sys.argv with
    | _ :: path :: _ -> read_file path
    | _ -> (
        match Sys.getenv_opt "QOCQ_CONTRACT" with
        | Some p -> read_file p
        | None -> failwith "QOCQ_CONTRACT is not set (the acceptance contract file)")
  in
  check "the contract defines every code"
    (List.for_all
       (fun code ->
         contains req ("`" ^ code ^ "`")
         && contains req ("| `" ^ code ^ "` |"))
       Qocq.refusal_codes);
  check "the contract states the accept-iff subset" (contains req "accept-iff");
  check "the contract carries nine acceptance criteria" (contains req "AC-9.");
  check "the contract carries the corpus table" (contains req "third-party/quint/bankTest.qnt");

  (* The vendored decoder smoke cells: the fixture and the three pilots. *)
  (match Spec.load "test/fixtures/invariant-basics.qnt" with
  | Error msg ->
      incr failures;
      Printf.printf "FAIL decoder loads the fixture: %s\n" msg
  | Ok loaded ->
      check "decoder loads the fixture" true;
      check "fixture has one entry module" (List.length loaded.Spec.program.Ir.modules >= 1);
      let decls = Spec.source_declarations loaded.Spec.program in
      check "fixture declarations are read" (List.length decls = 18);
      check "fixture carries no type declarations"
        (List.length (Quint_types.typedefs loaded.Spec.json) = 0);
      let r = Classify.classify loaded in
      check "fixture is an emit entry"
        (match r.Classify.verdict with Classify.Emit -> true | Classify.Refuse -> false);
      check "fixture selects six properties" (r.Classify.properties = 6));
  List.iter
    (fun rel ->
      let path = Filename.concat (corpus_root ()) rel in
      if Sys.file_exists path then
        (match Spec.load path with
        | Error msg ->
            incr failures;
            Printf.printf "FAIL decoder loads %s: %s\n" rel msg
        | Ok loaded ->
            check ("decoder loads " ^ rel)
              (Spec.source_declarations loaded.Spec.program <> []))
      else Printf.printf "ok   decoder cell skipped (absent %s)\n" path)
    [ "synthetic/invariant-basics.qnt";
      "real/quint-audit/spec/rundisc.qnt";
      "third-party/quint/two_phase_commit_modules.qnt" ];
  if !failures = 0 then begin
    print_endline "RESULT: pass";
    print_endline "END-MARKER-QOCQ-TEST"
  end else begin
    Printf.printf "RESULT: fail (%d)\n" !failures;
    exit 1
  end
