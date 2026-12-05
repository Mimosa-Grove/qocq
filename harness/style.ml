(* The mechanical text rules over the repository's own text.
   Licence: AGPL-3.0-or-later.

   This file is itself walked by the rule it implements, so the pattern tables
   below are assembled from fragments: no banned token appears as a literal
   byte sequence in this source. *)

module H = Hutil

let tty = try Unix.isatty Unix.stdout with _ -> false

let line fmt =
  Printf.ksprintf
    (fun s ->
      print_string s;
      if tty then flush stdout)
    fmt

let em_dash = "\xe2\x80\x94"
let en_dash = "\xe2\x80\x93"

let suffixes = [ ".md"; ".ml"; ".mli"; ".sh"; ".v"; ".qnt" ]
let bare_names = [ "dune"; "dune-project"; "run_tests.sh" ]
let excluded = [ "harness/style.ml" ]

let literals =
  [ em_dash; en_dash;
    "T" ^ "ODO";
    "F" ^ "IXME";
    "T" ^ "BD";
    "trade" ^ "off";
    "corrupt by " ^ "design";
    "worth " ^ "noting";
    "what that " ^ "means";
    "in other " ^ "words" ]

let words =
  [ "hon" ^ "est";
    "hon" ^ "estly";
    "actu" ^ "ally";
    "con" ^ "cretely";
    "sim" ^ "ply";
    "ba" ^ "sically";
    "es" ^ "sentially";
    "re" ^ "ally";
    "tru" ^ "ly";
    "argu" ^ "ably";
    "no" ^ "tably";
    "import" ^ "antly";
    "cle" ^ "arly";
    "obvi" ^ "ously";
    "beha" ^ "vior";
    "beha" ^ "vioral";
    "col" ^ "or";
    "col" ^ "orful" ]

let substrings = [ "i" ^ "ze"; "i" ^ "zed"; "i" ^ "zing"; "i" ^ "zation" ]
let legit_tokens = [ "s" ^ "i" ^ "ze"; "s" ^ "i" ^ "zed"; "s" ^ "i" ^ "zes" ]

(* true for an ASCII letter, digit or underscore byte *)
let alnum b =
  (b >= 'a' && b <= 'z')
  || (b >= 'A' && b <= 'Z')
  || (b >= '0' && b <= '9')
  || b = '_'

(* the identifier-shaped token of the line that holds index i *)
let token_at s i =
  let start = ref i in
  while !start > 0 && alnum s.[!start - 1] do
    decr start
  done;
  let stop = ref (i + 1) in
  let n = String.length s in
  while !stop < n && alnum s.[!stop] do
    incr stop
  done;
  String.sub s !start (!stop - !start)

let spelling_hit s i = not (List.mem (token_at s i) legit_tokens)

let candidate name rel =
  (not (H.has_prefix "_build/" rel))
  && (not (H.has_prefix ".git/" rel))
  && name <> "LICENSE"
  && (not (List.mem rel excluded))
  && (List.mem name bare_names
      || List.exists (fun suffix -> H.has_suffix suffix name) suffixes)

(* relative paths of the covered text files, in the original's depth-first
   order: every directory's entries sorted, descent at the entry's position *)
let walk root =
  let out = ref [] in
  let rec go dir rel =
    List.iter
      (fun e ->
        let p = dir ^ "/" ^ e in
        let r = rel ^ e in
        if Hosts.exists p then
          if Hosts.is_dir p then go p (r ^ "/")
          else if candidate e r then out := r :: !out)
      (Hosts.dir_sorted dir)
  in
  go root "";
  List.rev !out

(* true when the word occurs in the line between non-word bytes *)
let word_hits s word =
  let wl = String.length word and n = String.length s in
  let hit = ref false and i = ref 0 and go = ref true in
  while !go do
    match H.find_from word s !i with
    | None -> go := false
    | Some j ->
        let before = if j > 0 then s.[j - 1] else ' ' in
        let k = j + wl in
        let after = if k < n then s.[k] else ' ' in
        if (not (alnum before)) && not (alnum after) then hit := true;
        i := j + wl
  done;
  !hit

let run (args : string list) =
  let root = match args with a :: _ -> a | [] -> "." in
  let hits = ref 0 in
  List.iter
    (fun rel ->
      let path = root ^ "/" ^ rel in
      let text = H.read_file path in
      let n = ref 0 in
      List.iter
        (fun text_line ->
          incr n;
          List.iter
            (fun lit ->
              if H.contains lit text_line then begin
                incr hits;
                line "HIT %s:%d %s\n" rel !n lit
              end)
            literals;
          List.iter
            (fun word ->
              if word_hits text_line word then begin
                incr hits;
                line "HIT %s:%d %s\n" rel !n word
              end)
            words;
          List.iter
            (fun sub ->
              let i = ref 0 and go = ref true in
              while !go do
                match H.find_from sub text_line !i with
                | None -> go := false
                | Some j ->
                    if spelling_hit text_line j then begin
                      incr hits;
                      line "HIT %s:%d %s\n" rel !n (token_at text_line j)
                    end;
                    i := j + 1
              done)
            substrings)
        (H.split "\n" text))
    (walk root);
  line "style hits: %d\n" !hits;
  line "%s" (if !hits = 0 then "RESULT: pass\n" else "RESULT: fail\n");
  line "END-MARKER-STYLE\n";
  if !hits = 0 then 0 else 1
