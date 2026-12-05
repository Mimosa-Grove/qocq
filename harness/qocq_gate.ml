(* qocq-gate: the native harness gate. Licence: AGPL-3.0-or-later.
   Why: one native binary dispatches the instruments by name, runs the
   instrument families batched under one invocation, and proves the digest
   layer against git. *)

let usage () =
  print_string
    "qocq-gate - the native qocq harness gate\n\
     usage: qocq-gate census [CORPUS] [CONTRACT]\n\
     \       qocq-gate term-census [CONTRACT]\n\
     \       qocq-gate node-classes [CORPUS] [BIN]\n\
     \       qocq-gate census-family CORPUS CONTRACT BIN\n\
     \       qocq-gate sweep [CORPUS] [CONTRACT] [BIN]\n\
     \       qocq-gate family-sweep [CONTRACT] [CORPUS]\n\
     \       qocq-gate pin-check [CONTRACT]\n\
     \       qocq-gate pin-gate [BIN]\n\
     \       qocq-gate spec-set-check\n\
     \       qocq-gate verify-corpus [CORPUS]\n\
     \       qocq-gate contract-drift [COPY] [--self-test]\n\
     \       qocq-gate style [ROOT]\n\
     \       qocq-gate golden [CORPUS] [BIN]\n\
     \       qocq-gate compile-emitted [GOLDEN]\n\
     \       qocq-gate compile-pilot [PILOT]\n\
     \       qocq-gate refusal-subjects [BIN]\n\
     \       qocq-gate spec-mirror [CORPUS] [BIN]\n\
     \       qocq-gate note-leg-test [CONTRACT] [CORPUS]\n\
     \       qocq-gate emitted-cells [CORPUS] [BIN]\n\
     \       qocq-gate cli-cells [BIN]\n\
     \       qocq-gate mirror-cells CONTRACT CORPUS PILOT BIN\n\
     \       qocq-gate mirror-cells --cell NAME [ARGS]\n\
     \       qocq-gate git-blobs\n"

let family args =
  match args with
  | corpus :: contract :: bin :: _ ->
      let a = Census.run [ corpus; contract ] in
      let b = Term_census.run [ contract ] in
      let c = Node_classes.run [ corpus; bin ] in
      if a = 0 && b = 0 && c = 0 then begin
        print_string "RESULT: pass\n";
        print_string "END-MARKER-CENSUS-FAMILY\n";
        0
      end
      else begin
        print_string "RESULT: fail\n";
        print_string "END-MARKER-CENSUS-FAMILY\n";
        1
      end
  | _ ->
      Printf.printf "qocq-gate census-family needs CORPUS CONTRACT BIN\n";
      2

let mirror args =
  match args with
  | "--cell" :: name :: rest -> Mirror.run_cell name rest
  | [ contract; corpus; pilot; bin ] -> Mirror.run_family contract corpus pilot bin
  | _ ->
      Printf.printf "qocq-gate mirror-cells needs CONTRACT CORPUS PILOT BIN\n";
      2

let () =
  match Array.to_list Sys.argv with
  | _ :: "census" :: args -> exit (Census.run args)
  | _ :: "term-census" :: args -> exit (Term_census.run args)
  | _ :: "node-classes" :: args -> exit (Node_classes.run args)
  | _ :: "census-family" :: args -> exit (family args)
  | _ :: "sweep" :: args -> exit (Sweep.run args)
  | _ :: "family-sweep" :: args -> exit (Family_sweep.run args)
  | _ :: "pin-check" :: args -> exit (Pins.run_pin_check args)
  | _ :: "pin-gate" :: args -> exit (Pins.run_pin_gate args)
  | _ :: "spec-set-check" :: args -> exit (Pins.run_spec_set args)
  | _ :: "verify-corpus" :: args -> exit (Pins.run_verify_corpus args)
  | _ :: "contract-drift" :: args -> exit (Contract_drift.run args)
  | _ :: "style" :: args -> exit (Style.run args)
  | _ :: "golden" :: args -> exit (Golden.run_golden args)
  | _ :: "compile-emitted" :: args -> exit (Golden.run_compile_emitted args)
  | _ :: "compile-pilot" :: args -> exit (Golden.run_compile_pilot args)
  | _ :: "refusal-subjects" :: args -> exit (Extra.run_refusal args)
  | _ :: "spec-mirror" :: args -> exit (Extra.run_spec_mirror args)
  | _ :: "note-leg-test" :: args -> exit (Extra.run_note_leg args)
  | _ :: "emitted-cells" :: args -> exit (Extra.run_emitted args)
  | _ :: "cli-cells" :: args -> exit (Extra.run_cli args)
  | _ :: "mirror-cells" :: args -> exit (mirror args)
  | _ :: "git-blobs" :: args -> exit (Gitblobs.run args)
  | _ ->
      usage ();
      exit 2
