(* Qocq command line. Licence: AGPL-3.0-or-later.
   Why: the emitter's entry points - emit, emit --check and classify.
   See section 7. *)

open Qocq_lib

let usage () =
  print_string
    "qocq 0.1.0 - the Quint to Rocq bridge\n\
     usage: qocq emit [--check] [--out DIR] [--strengthen FILE] SPEC.qnt [NAME ...]\n\
     \       qocq classify SPEC.qnt [NAME ...]\n\
     \       qocq --codes | qocq --version\n"

let rec parse_args opts = function
  | [] -> Ok opts
  | "--check" :: rest -> parse_args { opts with Driver.check = true } rest
  | "--out" :: dir :: rest -> parse_args { opts with Driver.out = Some dir } rest
  | "--strengthen" :: file :: rest ->
      parse_args { opts with Driver.strengthen = Some file } rest
  | "--quint" :: bin :: rest -> parse_args { opts with Driver.quint = Some bin } rest
  | arg :: rest ->
      if String.length arg > 0 && arg.[0] = '-' then Error ("unknown option " ^ arg)
      else parse_args { opts with Driver.names = opts.Driver.names @ [ arg ] } rest

(* The classification boundary converts an escape exhaustion to
   [Escape_exhausted]; the one handler here gives every command path the same
   stderr line and exit code, with no artefact. *)
let () =
  try
    match Array.to_list Sys.argv with
    | _ :: "--version" :: _ ->
        print_endline Qocq.version;
        exit 0
    | _ :: "--codes" :: _ ->
        List.iter print_endline Qocq.refusal_codes;
        exit 0
    | _ :: command :: rest -> (
        match parse_args Driver.default_opts rest with
        | Error msg ->
            prerr_endline ("qocq: " ^ msg);
            usage ();
            exit 2
        | Ok opts when opts.Driver.names = [] ->
            usage ();
            exit 2
        | Ok opts -> (
            match command with
            | "emit" ->
                let opts = { opts with Driver.check = opts.Driver.check } in
                if opts.Driver.check then exit (Driver.run_check opts)
                else exit (Driver.run_emit opts)
            | "classify" -> exit (Driver.run_classify opts)
            | "report" -> exit (Driver.run_report opts)
            | _ ->
                usage ();
                exit 2))
    | [ _ ] | [] ->
        usage ();
        exit 2
  with
  | Classify.Escape_exhausted msg | Emit.Escape_unsettled msg ->
      Printf.eprintf "qocq: %s\n" msg;
      exit 2
