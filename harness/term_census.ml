(* Census family, port 2: the pin and obligation term census.
   Licence: AGPL-3.0-or-later.
   Why: the term census checks the section 7.2 vocabulary, END-MARKERs
   included, and prints one line for each term it finds. *)

module H = Hutil

let compounds =
  [ "revision pin"; "toolchain pin"; "pinned toolchain"; "pinned copy";
    "vendored, pinned"; "version pin"; "hash-pinned"; "pin line"; "pin record";
    "pin gate"; "pin unit"; "pin file"; "spec.pin"; "pinned statement";
    "statement pinning"; "pin.log"; "pin-statement-moved"; "pin-missing";
    "pin-moved.pin"; "pin-missing.pin"; "spec.obligations.v";
    "unproved obligation"; "obligation-only"; "obligation count" ]

let pin_sections =
  [ "header"; "2.1"; "5.5"; "5.7"; "6.1"; "6.2"; "6.3"; "6.5"; "7.1"; "7.2";
    "7.3"; "8"; "10"; "11" ]

let forbidden =
  [ "one obligation per selected"; "obligation count `P`";
    "`P` is the obligation"; "per-property statement"; "selected obligation";
    "its obligation"; "second obligation"; "obligation shape applies";
    "obligation's statement"; "adds no obligation"; "no second obligation" ]

let ascii_lower s =
  String.map (fun c -> if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c) s

(* lowercase alphabetic runs of a line *)
let words line =
  let out = ref [] and buf = Buffer.create 16 in
  String.iter
    (fun ch ->
      let b = Char.code ch in
      let b = if b >= 65 && b <= 90 then b + 32 else b in
      if (b >= 97 && b <= 122) || (b >= 48 && b <= 57) then
        Buffer.add_char buf (Char.chr b)
      else begin
        if Buffer.length buf > 0 then out := Buffer.contents buf :: !out;
        Buffer.clear buf
      end)
    line;
  if Buffer.length buf > 0 then out := Buffer.contents buf :: !out;
  List.rev !out

(* true when the line carries a classified pin compound *)
let compound line_low = List.exists (fun c -> H.contains c line_low) compounds

(* section id from a heading line, or the empty string *)
let section_of line =
  if H.has_prefix "## " line || H.has_prefix "### " line then begin
    let rest = H.trim (H.sub_from line (if H.has_prefix "### " line then 4 else 3)) in
    let head =
      match H.find_opt " " rest with Some sp -> H.sub rest 0 sp | None -> rest
    in
    H.trim_chars head "."
  end
  else ""

let run args =
  let path =
    match args with
    | a :: _ -> a
    | [] -> (
        match Sys.getenv_opt "QOCQ_CONTRACT" with
        | Some p -> p
        | None -> failwith "QOCQ_CONTRACT is not set")
  in
  let text = H.read_file path in
  let lines = H.split "\n" text in
  let ok = ref true in
  let section = ref "header" in
  let pin_lines = ref 0 and obligation_lines = ref 0 and unclassified = ref 0 in
  let line_no = ref 0 in
  List.iter
    (fun line ->
      incr line_no;
      let s = section_of line in
      if s <> "" then section := s;
      let ws = words line in
      let pin =
        List.mem "pin" ws || List.mem "pins" ws || List.mem "pinned" ws
        || List.mem "pinning" ws
      in
      let obligation = List.mem "obligation" ws || List.mem "obligations" ws in
      if pin then begin
        incr pin_lines;
        let low = ascii_lower line in
        if not (compound low || List.mem !section pin_sections) then begin
          Printf.printf "UNCLASSIFIED line %d [section %s] %s\n" !line_no
            !section (H.trim line);
          incr unclassified;
          ok := false
        end
      end;
      if obligation then incr obligation_lines;
      List.iter
        (fun f ->
          if H.contains f (ascii_lower line) then begin
            Printf.printf "FORBIDDEN line %d: %s\n" !line_no f;
            ok := false
          end)
        forbidden)
    lines;
  let defs =
    List.fold_left
      (fun n line ->
        if H.contains "the sha256 of its normalised Gallina text" line then n + 1
        else n)
      0 lines
  in
  if defs <> 1 then begin
    Printf.printf "FAIL pin definition sentences=%d (expected 1)\n" defs;
    ok := false
  end;
  let exists =
    List.fold_left
      (fun n line ->
        if H.contains "`SPEC.pin` exists for every emit entry" line then n + 1
        else n)
      0 lines
  in
  if exists <> 1 then begin
    Printf.printf "FAIL unconditional-pin sentences=%d (expected 1)\n" exists;
    ok := false
  end;
  Printf.printf "TERM pin-lines=%d obligation-lines=%d unclassified=%d\n"
    !pin_lines !obligation_lines !unclassified;
  print_string (if !ok then "TERM: PASS\n" else "TERM: FAIL\n");
  print_string "END-MARKER-TERM\n";
  if !ok then 0 else 1
