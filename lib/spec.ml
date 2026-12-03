(* Qocq spec loading. Licence: AGPL-3.0-or-later.
   Why: one path from a .qnt file to the vendored decoder's typed IR.
   The decoder is the only Quint reading path; see vendor/PROVENANCE.md. *)

type loaded = {
  program : Ir.program;
  json : Yojson.Safe.t;  (* the raw parse output, for the type trees *)
  path : string;         (* the spec path as given on the command line *)
  absolute : string;     (* the same file, resolved for quint's source map *)
  source_text : string;
}

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let remove_if_exists path = try Sys.remove path with Sys_error _ -> ()

(* The vendored decoder refuses non-ASCII source. Three corpus entries carry a
   non-ASCII character in a comment, and quint's source map indexes count
   characters rather than bytes once such a character appears. Replacing each
   UTF-8 sequence with one '?' gives a one-byte-per-character text whose
   indexes line up with the map. The mask touches the decoder's copy only;
   quint parses the original bytes. *)
let mask_non_ascii text =
  if not (String.exists (fun c -> Char.code c > 127) text) then text
  else begin
    let buf = Buffer.create (String.length text) in
    let n = String.length text in
    let i = ref 0 in
    while !i < n do
      let c = Char.code text.[!i] in
      if c < 128 then begin
        Buffer.add_char buf text.[!i];
        incr i
      end
      else begin
        Buffer.add_char buf '?';
        incr i;
        while !i < n && Char.code text.[!i] land 0xC0 = 0x80 do incr i done
      end
    done;
    Buffer.contents buf
  end

(* A failed parse writes its diagnostics into the parse output, never stderr:
   the raw parse JSON carries an "errors" array whose entries name the code,
   the explanation and the first location. Report that, not an empty message
   (section 5.5's diagnosis rule; the loader discards the file otherwise). *)
let parse_error_text path code ir_path stderr =
  let fallback =
    Printf.sprintf "%s: quint parse exited %d: %s" path code (String.trim stderr)
  in
  match (try Some (Yojson.Safe.from_file ir_path) with _ -> None) with
  | None -> fallback
  | Some json -> (
      match Quint_types.field "errors" json with
      | Some (`List (err :: _)) -> (
          let explanation =
            match Quint_types.field "explanation" err with
            | Some (`String s) -> s
            | _ -> "parse error"
          in
          let position =
            match Quint_types.field "locs" err with
            | Some (`List (loc :: _)) -> (
                match Quint_types.field "start" loc with
                | Some start -> (
                    let int_of key =
                      match Quint_types.field key start with
                      | Some (`Int n) -> Some n
                      | _ -> None
                    in
                    match (int_of "line", int_of "col") with
                    | Some line, Some col ->
                        Printf.sprintf " (line %d, column %d)" (line + 1) (col + 1)
                    | _ -> "")
                | None -> "")
            | _ -> ""
          in
          Printf.sprintf "%s: quint parse exited %d: %s%s" path code explanation
            position)
      | _ -> fallback)

(* Parse [path] with quint and decode the JSON parse output. [quint] overrides
   the binary; the default is PATH resolution, as the vendored runner does. *)
let load ?quint path =
  match Quint_parse.resolve ~quint with
  | Error msg -> Error msg
  | Ok binary -> (
      match read_file path with
      | exception Sys_error msg -> Error (path ^ ": " ^ msg)
      | source_text ->
          let absolute =
            if Filename.is_relative path then
              try Unix.realpath path
              with Unix.Unix_error _ -> Filename.concat (Sys.getcwd ()) path
            else path
          in
          let ir_path = Filename.temp_file "qocq-ir-" ".json" in
          let map_path = Filename.temp_file "qocq-map-" ".json" in
          let outcome =
            Quint_parse.run ~quint:binary
              ~args:
                [ "parse"; "--out"; ir_path; "--source-map"; map_path; absolute ]
              ~timeout_s:60.
          in
          let result =
            if outcome.timed_out then Error (path ^ ": quint parse timed out")
            else
              match outcome.rc with
              | Some 0 -> (
                  match
                    (Ir_decode.decode_program_from_files ~ir_path ~map_path
                        ~source_path:absolute ~source_text:(mask_non_ascii source_text),
                      Ir_decode.read_json ir_path )
                  with
                  | Ok program, Ok json ->
                      Ok { program; json; path; absolute; source_text }
                  | Error e, _ ->
                      Error (Ir_decode.describe_error ~source:path e)
                  | Ok _, Error msg -> Error (path ^ ": " ^ msg))
              | Some code ->
                  Error (parse_error_text path code ir_path outcome.stderr)
              | None -> Error (path ^ ": quint parse did not exit")
          in
          remove_if_exists ir_path;
          remove_if_exists map_path;
          result)

(* The entry module is the module defined by the submitted file. *)
let entry_module (program : Ir.program) =
  List.find_opt (fun (m : Ir.module_) -> Ir.is_entry_module program m) program.modules

let declarations (program : Ir.program) =
  match entry_module program with None -> [] | Some m -> m.Ir.declarations

(* Declarations in source order. The parse IR's order is a topological order;
   the emitter's output order is the source's. *)
let source_declarations (program : Ir.program) =
  let order (d : Ir.declaration) = d.Ir.decl_span.Ir.start_pos.Ir.index in
  List.sort (fun a b -> compare (order a) (order b)) (declarations program)
