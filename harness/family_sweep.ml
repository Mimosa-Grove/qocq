(* The standing contract-family sweep. Licence: AGPL-3.0-or-later.
   Why: the sweep checks the contract's declared spans, count pairs and corpus
   shapes, and reads its own manifest entry for the span and count tables. *)

module H = Hutil

(* a family scan result: token sites, hit-line count and the hit lines *)
type fam = { sites : int; lines : int; hits : (int * string) list }

let ascii_lower s =
  String.map
    (fun c -> if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c)
    s

(* true for a letter, digit or underscore byte *)
let word_char b =
  (b >= 65 && b <= 90) || (b >= 97 && b <= 122) || (b >= 48 && b <= 57) || b = 95

(* true when s at i, length n, stands on word boundaries *)
let word_at s i n =
  let len = String.length s in
  let before = if i > 0 then Char.code s.[i - 1] else -1 in
  let after = if i + n < len then Char.code s.[i + n] else -1 in
  (not (before >= 0 && word_char before)) && not (after >= 0 && word_char after)

(* whole-word token sites, the line count and the hit lines *)
let family text toks =
  let sites = ref 0 and lines = ref 0 and line_no = ref 0 in
  let hits = ref [] in
  List.iter
    (fun line ->
      incr line_no;
      let hit = ref false in
      List.iter
        (fun t ->
          let tl = String.length t in
          let at = ref 0 and go = ref true in
          while !go do
            match H.find_from t line !at with
            | None -> go := false
            | Some j ->
                if word_at line j tl then begin
                  incr sites;
                  hit := true
                end;
                at := j + tl
          done)
        toks;
      if !hit then begin
        incr lines;
        hits := (!line_no, line) :: !hits
      end)
    (H.split "\n" text);
  { sites = !sites; lines = !lines; hits = List.rev !hits }

(* backtick bytes on a line *)
let tick_count line =
  String.fold_left (fun n c -> if c = '`' then n + 1 else n) 0 line

(* true when a trimmed line opens or closes a fenced block *)
let fence_line line = H.has_prefix "```" (H.trim line)

let number_table =
  [ ("one", 1); ("two", 2); ("three", 3); ("four", 4); ("five", 5);
    ("six", 6); ("seven", 7); ("eight", 8); ("nine", 9); ("ten", 10);
    ("eleven", 11); ("twelve", 12); ("thirteen", 13); ("fourteen", 14);
    ("fifteen", 15); ("sixteen", 16); ("seventeen", 17); ("eighteen", 18);
    ("nineteen", 19); ("twenty", 20) ]

let all_digits s =
  s <> ""
  &&
  let ok = ref true in
  String.iter (fun c -> if not (c >= '0' && c <= '9') then ok := false) s;
  !ok

(* the integer a number word names, or -1 *)
let count_word w =
  if all_digits w then int_of_string w
  else
    match List.assoc_opt (ascii_lower w) number_table with
    | Some n -> n
    | None -> -1

(* the run of backticked names at the tail's head, separated by commas or
   `and`; 0 when the tail does not open with a backtick run *)
let ticked_names tail =
  let s = ref (H.trim tail) and n = ref 0 and go = ref true in
  while !go do
    if not (H.has_prefix "`" !s) then go := false
    else
      match H.find_opt "`" (H.sub_from !s 1) with
      | None -> go := false
      | Some close ->
          incr n;
          s := H.trim (H.sub_from !s (close + 2));
          if H.has_prefix "," !s then s := H.trim (H.sub_from !s 1)
          else if H.has_prefix "and " !s then s := H.trim (H.sub_from !s 4)
          else go := false
  done;
  !n

let count_char c s =
  String.fold_left (fun n x -> if x = c then n + 1 else n) 0 s

(* enumerated items after a colon: semicolon segments, bullet/table rows,
   or a run of backticked comma names *)
let colon_segments tail =
  let lines =
    List.filter (fun l -> H.trim l <> "") (H.split "\n" tail)
  in
  let bullets =
    List.length (List.filter (fun l -> H.has_prefix "- " (H.trim l)) lines)
  in
  let table_rows =
    List.length
      (List.filter
         (fun l -> H.has_prefix "| " (H.trim l) && not (H.contains "---" l))
         lines)
  in
  let semis = count_char ';' tail in
  let ticks = ticked_names tail in
  if bullets > 0 then bullets
  else if table_rows > 0 then table_rows
  else if semis > 0 then semis + 1
  else if ticks > 0 then ticks
  else 0

let number_words =
  [ "one"; "two"; "three"; "four"; "five"; "six"; "seven"; "eight"; "nine";
    "ten"; "eleven"; "twelve"; "thirteen"; "fourteen"; "fifteen"; "sixteen";
    "seventeen"; "eighteen"; "nineteen"; "twenty" ]

(* the first sentence terminator from `from` as an exclusive end: a period
   followed by whitespace or at the paragraph end, or a table cell separator *)
let sentence_end s from =
  let len = String.length s in
  let i = ref from and stop = ref len and go = ref true in
  while !go && !i < len do
    let c = Char.code s.[!i] in
    let period_end =
      c = 46
      && (!i + 1 = len
         ||
         let nxt = Char.code s.[!i + 1] in
         nxt = 32 || nxt = 10 || nxt = 9)
    in
    if c = 124 || period_end then begin
      stop := !i;
      go := false
    end
    else incr i
  done;
  !stop

(* count-phrase hits that introduce a colon list: (word, noun, colon-at) *)
let b4_matches para nouns =
  let out = ref [] in
  let seen = Hashtbl.create 64 in
  let low = ascii_lower para in
  let record pos noun w rel =
    let key = string_of_int pos ^ ":" ^ noun in
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.replace seen key ();
      out := (w, noun, rel) :: !out
    end
  in
  List.iter
    (fun w ->
      let at = ref 0 and go = ref true in
      while !go do
        let pat = w ^ " " in
        match H.find_from pat low !at with
        | None -> go := false
        | Some j ->
            let stop = sentence_end low j in
            List.iter
              (fun noun ->
                match H.find_from noun low j with
                | Some k when k < stop ->
                    let base = k + String.length noun in
                    if base <= stop then (
                      match H.find_from ":" low base with
                      | Some rel when rel < stop -> record j noun w rel
                      | _ -> ())
                | _ -> ())
              nouns;
            at := j + String.length pat
      done)
    number_words;
  let len = String.length low in
  let dat = ref 0 and dgo = ref true in
  while !dgo do
    let d = ref (-1) and i = ref !dat in
    while !d = -1 && !i < len do
      let c = Char.code low.[!i] in
      if c >= 48 && c <= 57 then d := !i else incr i
    done;
    if !d = -1 then dgo := false
    else begin
      let e = ref !d in
      while
        !e < len
        &&
        let c = Char.code low.[!e] in
        c >= 48 && c <= 57
      do
        incr e
      done;
      let w = H.sub low !d !e in
      let stop = sentence_end low !d in
      List.iter
        (fun noun ->
          match H.find_from noun low !d with
          | Some k when k < stop ->
              let base = k + String.length noun in
              if base <= stop then (
                match H.find_from ":" low base with
                | Some rel when rel < stop -> record !d noun w rel
                | _ -> ())
          | _ -> ())
        nouns;
      dat := !e
    end
  done;
  List.rev !out

(* the count-with-list pairs inside one paragraph *)
let b4_para start para nouns =
  let ok = ref true in
  List.iter
    (fun (w, noun, colon_at) ->
      let stated = count_word w in
      let enum = colon_segments (H.sub_from para (colon_at + 1)) in
      if enum > 0 then
        if stated = enum then
          Printf.printf "B4 %s count=%d enumerated=%d ok\n" noun stated enum
        else begin
          Printf.printf "B4 FAIL %s stated=%d enumerated=%d line=%d\n" noun stated
            enum (start + 1);
          ok := false
        end)
    (b4_matches para nouns);
  !ok

(* count-with-list pairs over every paragraph *)
let check_b4 text nouns =
  let ok = ref true in
  let lines = Array.of_list (H.split "\n" text) in
  let n = Array.length lines in
  let i = ref 0 in
  while !i < n do
    while !i < n && H.trim lines.(!i) = "" do
      incr i
    done;
    if !i < n then begin
      let start = !i in
      let buf = Buffer.create 512 in
      while !i < n && H.trim lines.(!i) <> "" do
        Buffer.add_string buf lines.(!i);
        Buffer.add_char buf '\n';
        incr i
      done;
      if not (b4_para start (Buffer.contents buf) nouns) then ok := false
    end
  done;
  !ok

(* relative paths of every .qnt file under root, sorted *)
let walk root =
  let out = ref [] in
  let rec go d rel =
    List.iter
      (fun e ->
        let p = d ^ "/" ^ e in
        if not (Sys.file_exists p) then ()
        else if (try Sys.is_directory p with _ -> false) then
          go p (rel ^ e ^ "/")
        else if H.has_suffix ".qnt" e then out := (rel ^ e) :: !out)
      (Hosts.dir_sorted d)
  in
  go root "";
  List.sort String.compare !out

(* the first index from at that is not space, newline or tab *)
let skip_space s at =
  let len = String.length s in
  let i = ref at in
  while !i < len && (s.[!i] = ' ' || s.[!i] = '\n' || s.[!i] = '\t') do
    incr i
  done;
  !i

(* the run of letters starting at at *)
let run_word s at =
  let len = String.length s in
  let i = ref at in
  let b = Buffer.create 16 in
  while
    !i < len
    &&
    let c = Char.code s.[!i] in
    (c >= 97 && c <= 122) || (c >= 65 && c <= 90)
  do
    Buffer.add_char b s.[!i];
    incr i
  done;
  Buffer.contents b

(* true when the first brace group from at, searched before lim, carries a
   top-level bar *)
let top_disj s at lim =
  match H.find_from "{" s at with
  | None -> false
  | Some open_ ->
      if open_ >= lim then false
      else begin
        let len = String.length s in
        let depth = ref 0 and i = ref open_ and found = ref false in
        let go = ref true in
        while !go && !i < len do
          let c = Char.code s.[!i] in
          if c = 123 then incr depth
          else if c = 125 then begin
            decr depth;
            if !depth = 0 then go := false
          end
          else if c = 124 && !depth = 1 then found := true;
          incr i
        done;
        !found
      end

(* conj, any or disj from the init action's top-level body; none when absent *)
let action_init_shape text =
  let anchor = "action init" in
  let alen = String.length anchor in
  let i = ref (H.find_opt anchor text) and go = ref true in
  while !go do
    match !i with
    | None -> go := false
    | Some idx ->
        if word_at text idx alen then go := false
        else i := H.find_from anchor text (idx + 1)
  done;
  match !i with
  | None -> "none"
  | Some idx ->
      let na = H.find_from "action " text (idx + alen) in
      let lim = match na with None -> String.length text | Some na -> na in
      (match H.find_from "=" text (idx + alen) with
      | None -> "other"
      | Some eq ->
          if eq >= lim then "other"
          else begin
            let p = skip_space text (eq + 1) in
            let w = run_word text p in
            if w = "all" then "conj"
            else if w = "any" then "any"
            else if top_disj text p lim then "disj"
            else "other"
          end)

(* corpus path to accept-table verdict, from the contract's census table *)
let verdict_table text =
  let out = Hashtbl.create 128 in
  List.iter
    (fun line ->
      let t = H.trim line in
      if H.has_prefix "| real/" t then begin
        let cells =
          List.filter (fun c -> c <> "") (List.map H.trim (H.split "|" t))
        in
        if List.length cells >= 2 then
          Hashtbl.replace out (List.nth cells 0) (List.nth cells 1)
      end)
    (H.split "\n" text);
  out

(* corpus body shapes; an accepted file with a disjunctive init fails *)
let check_b5 root contract_text =
  if not (Sys.file_exists root) then begin
    Printf.printf "B5 FAIL corpus root missing: %s\n" root;
    false
  end
  else begin
    let verdicts = verdict_table contract_text in
    let files = walk root in
    let counts = Hashtbl.create 8 in
    List.iter
      (fun k -> Hashtbl.replace counts k 0)
      [ "conj"; "any"; "disj"; "other"; "none"; "def"; "val"; "setelem" ];
    let get k =
      match Hashtbl.find_opt counts k with Some n -> n | None -> 0
    in
    let bump k = Hashtbl.replace counts k (1 + get k) in
    let ok = ref true in
    List.iter
      (fun f ->
        let text = H.read_file (root ^ "/" ^ f) in
        let shape = action_init_shape text in
        bump shape;
        (if shape = "any" || shape = "disj" then
           match Hashtbl.find_opt verdicts f with
           | Some "emit" ->
               Printf.printf "B5 FAIL accepted entry with a disjunctive init: %s\n"
                 f;
               ok := false
           | _ -> ());
        List.iter
          (fun line ->
            let t = H.trim line in
            if H.has_prefix "def " t then bump "def";
            if H.has_prefix "val " t then bump "val";
            if H.contains "Set[" t then bump "setelem")
          (H.split "\n" text))
      files;
    Printf.printf "B5 files=%d conj=%d any=%d disj=%d other=%d none=%d\n"
      (List.length files) (get "conj") (get "any") (get "disj") (get "other")
      (get "none");
    Printf.printf "B5 plain-def=%d plain-val=%d set-forms=%d\n" (get "def")
      (get "val") (get "setelem");
    !ok
  end

let jstr = function Jdn.Str s -> s | Jdn.Sym s -> s | _ -> ""

(* the family-sweep manifest entry; a missing entry or table fails closed *)
let read_manifest p =
  if not (Sys.file_exists p) then failwith ("manifest missing: " ^ p)
  else begin
    let data = Jdn.parse_file p in
    let instruments =
      match Jdn.field data "instruments" with
      | Some (Jdn.Arr xs) -> xs
      | _ -> []
    in
    let entry =
      List.find_opt
        (fun e -> Jdn.get_str e "path" = "harness/family_sweep.ml")
        instruments
    in
    match entry with
    | None -> failwith ("manifest " ^ p ^ " has no family-sweep entry")
    | Some entry ->
        List.iter
          (fun k ->
            match Jdn.field entry k with
            | Some (Jdn.Arr _) -> ()
            | _ ->
                failwith
                  ("manifest " ^ p ^ ": family-sweep entry has no " ^ k
                 ^ " table"))
          [ "span-continuations"; "count-nouns" ];
        entry
  end

let run args =
  let pos_args = List.filter (fun a -> not (H.has_prefix "--" a)) args in
  let contract =
    match pos_args with
    | p0 :: _ -> p0
    | [] -> (
        match Sys.getenv_opt "QOCQ_CONTRACT" with
        | Some p -> p
        | None -> failwith "QOCQ_CONTRACT is not set")
  in
  let corpus =
    match pos_args with
    | _ :: p1 :: _ -> p1
    | _ -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let repo_root = "." in
  let manifest = repo_root ^ "/instruments.jdn" in
  let text = H.read_file contract in
  let entry = read_manifest manifest in
  let list_field k =
    match Jdn.field entry k with
    | Some (Jdn.Arr xs) -> List.map jstr xs
    | _ -> []
  in
  let span_cont = list_field "span-continuations" in
  let count_nouns = list_field "count-nouns" in
  Printf.printf "FAMILY manifest=%s\n" manifest;
  let admit_tok = family text [ "Admitted" ] in
  let admit_prose = family text [ "admitting"; "admitted"; "admits"; "admit" ] in
  Printf.printf "B1 tokens=%d token-lines=%d prose=%d prose-lines=%d\n"
    admit_tok.sites admit_tok.lines admit_prose.sites admit_prose.lines;
  List.iter
    (fun (n, l) -> Printf.printf "B1 token line=%d %s\n" n l)
    admit_tok.hits;
  List.iter
    (fun (n, l) -> Printf.printf "B1 prose line=%d %s\n" n l)
    admit_prose.hits;
  let names = family text [ "names"; "named"; "naming"; "name" ] in
  Printf.printf "B2 names-lines=%d names-sites=%d\n" names.lines names.sites;
  List.iter (fun (n, l) -> Printf.printf "B2 name line=%d %s\n" n l) names.hits;
  let lines = Array.of_list (H.split "\n" text) in
  let b3_ok = ref true and odd = ref 0 and listed = ref 0 and fenced = ref 0 in
  Array.iteri
    (fun i l ->
      if tick_count l mod 2 = 1 then begin
        incr odd;
        if fence_line l then incr fenced
        else if
          List.exists (fun p -> H.find_opt p l <> None) span_cont
          || (i > 0 && List.exists (fun p -> H.find_opt p lines.(i - 1) <> None) span_cont)
        then incr listed
        else begin
          Printf.printf "B3 FAIL odd span unlisted line=%d text=%s\n" (i + 1) l;
          b3_ok := false
        end
      end)
    lines;
  Printf.printf "B3 odd=%d listed=%d fenced=%d\n" !odd !listed !fenced;
  let b4_ok = check_b4 text count_nouns in
  let b5_ok = check_b5 corpus text in
  let ok = ref true in
  if not (admit_tok.sites > 0) then ok := false;
  if not (names.sites > 0) then ok := false;
  if not !b3_ok then ok := false;
  if not b4_ok then ok := false;
  if not b5_ok then ok := false;
  Printf.printf "RESULT: %s\n" (if !ok then "pass" else "fail");
  print_string "END-MARKER-FAMILY\n";
  if !ok then 0 else 1
