(* Census family, port 1: the acceptance-table census.
   Licence: AGPL-3.0-or-later.
   Why: the census re-derives every acceptance-table cell from the corpus
   markers and the contract, and prints the table section 9.3 cites. *)

module H = Hutil

let codes =
  [ "R-TEMPORAL"; "R-MODULE"; "R-NO-MACHINE"; "R-PARAM"; "R-CONST"; "R-ASSUME";
    "R-TYPE-LIST"; "R-EXPR-UNIVERSE"; "R-EXPR-COLLECTION"; "R-EXPR-RANGE";
    "R-EXPR-ARITH"; "R-TYPE-SET-ELEM"; "R-TYPE-STR-OPEN"; "R-CONSTRUCT";
    "R-COMPANION-MISSING"; "R-RUN"; "R-VAL-SET"; "R-VAL-UNSELECTED" ]

let keywords =
  [ "module"; "import"; "export"; "instance"; "var"; "action"; "temporal";
    "const"; "assume"; "val"; "def"; "pure"; "invariant"; "observation";
    "type"; "run" ]

let member v coll = List.mem v coll

(* relative paths of every .qnt file under root, sorted *)
let walk root =
  let out = ref [] in
  let rec go d rel =
    let entries = try Sys.readdir d with _ -> [||] in
    Array.iter
      (fun e ->
        let p = d ^ "/" ^ e in
        if Sys.file_exists p then begin
          if (try Sys.is_directory p with _ -> false) then go p (rel ^ e ^ "/")
          else if H.has_suffix ".qnt" e then out := (rel ^ e) :: !out
        end)
      entries
  in
  go root "";
  List.sort String.compare !out

(* table row cells, trimmed *)
let trim_pipes line =
  List.filter (fun c -> c <> "") (List.map H.trim (H.split "|" line))

(* rows of the expected-result table (corpus paths only) *)
let table_rows text =
  List.filter_map
    (fun line ->
      let t = H.trim line in
      if H.has_prefix "| real/" t || H.has_prefix "| synthetic/" t
         || H.has_prefix "| third-party/" t
      then Some (trim_pipes t)
      else None)
    (H.split "\n" text)

(* text with // and /* */ comments blanked, line structure and strings kept *)
let strip_comments text =
  let n = String.length text in
  let out = Buffer.create n in
  let state = ref `Code in
  let i = ref 0 in
  while !i < n do
    let c = Char.code text.[!i] in
    let c2 = if !i + 1 < n then Char.code text.[!i + 1] else -1 in
    match !state with
    | `Code ->
        if c = 47 && c2 = 47 then begin
          state := `Line;
          Buffer.add_char out ' ';
          Buffer.add_char out ' ';
          i := !i + 2
        end
        else if c = 47 && c2 = 42 then begin
          state := `Block;
          Buffer.add_char out ' ';
          Buffer.add_char out ' ';
          i := !i + 2
        end
        else if c = 34 then begin
          Buffer.add_char out '"';
          state := `Str;
          incr i
        end
        else begin
          Buffer.add_char out (Char.chr c);
          incr i
        end
    | `Line ->
        if c = 10 then begin
          Buffer.add_char out '\n';
          state := `Code;
          incr i
        end
        else begin
          Buffer.add_char out ' ';
          incr i
        end
    | `Block ->
        if c = 42 && c2 = 47 then begin
          Buffer.add_char out ' ';
          Buffer.add_char out ' ';
          state := `Code;
          i := !i + 2
        end
        else if c = 10 then begin
          Buffer.add_char out '\n';
          incr i
        end
        else begin
          Buffer.add_char out ' ';
          incr i
        end
    | `Str ->
        if c = 92 then begin
          Buffer.add_char out '\\';
          if !i + 1 < n then Buffer.add_char out text.[!i + 1];
          i := !i + 2
        end
        else if c = 34 then begin
          Buffer.add_char out '"';
          state := `Code;
          incr i
        end
        else begin
          Buffer.add_char out (Char.chr c);
          incr i
        end
  done;
  Buffer.contents out

(* declaration-start lines of comment-stripped text, as (kind, line) pairs *)
let decl_lines text =
  let out = ref [] in
  List.iter
    (fun raw ->
      let line = H.trim raw in
      List.iter
        (fun kw -> if H.starts_kw line kw then out := (kw, line) :: !out)
        keywords;
      if H.starts_kw line "pure val" || H.starts_kw line "pure def" then
        out := ("pure", line) :: !out)
    (H.split "\n" text);
  List.rev !out

let count_kind decls kw =
  List.fold_left (fun n (k, _) -> if k = kw then n + 1 else n) 0 decls

(* names of record type declarations (type X = { ... }) *)
let record_type_names decls =
  List.filter_map
    (fun (kw, line) ->
      if kw = "type" && H.contains "= {" line then
        let toks = H.split " " (H.trim (H.sub_from line 4)) in
        match toks with
        | t0 :: _ -> Some (H.trim_chars t0 " =")
        | [] -> None
      else None)
    decls

(* true when a property declaration line names parameters before its = *)
let param_decl line =
  let p1 = H.find_opt "(" line and p2 = H.find_opt "=" line in
  (match p1 with
   | None -> false
   | Some a -> ( match p2 with None -> true | Some b -> a < b))

(* true for a pure def with a return type and no parameter list *)
let nullary_def line =
  let p1 = H.find_opt "(" line in
  let p2 = H.find_opt ":" line in
  let p3 = H.find_opt "=" line in
  H.has_prefix "pure def " line
  && p2 <> None
  && (p1 = None || (p3 <> None && Option.get p3 < Option.get p1))
  && (p3 = None || Option.get p2 < Option.get p3)

(* index of the line closing the { opened on line start (or the last line) *)
let block_end lines start =
  let depth = ref 0 and i = ref start and done_ = ref false in
  let len = Array.length lines in
  while (not !done_) && !i < len do
    String.iter
      (fun ch ->
        let b = Char.code ch in
        if b = 123 then incr depth
        else if b = 125 then begin
          decr depth;
          if !depth <= 0 then done_ := true
        end)
      lines.(!i);
    if not !done_ then incr i
  done;
  min !i (len - 1)

(* top-level comma-separated entries of the and { } block opened on start *)
let conjuncts lines start =
  let last = block_end lines start in
  let depth = ref 0 and items = ref 0 and text_item = ref false in
  for i = start to last do
    String.iter
      (fun ch ->
        let b = Char.code ch in
        if b = 123 then incr depth
        else if b = 125 then decr depth
        else if b = 44 then
          (if !depth = 1 then begin
             if !text_item then incr items;
             text_item := false
           end)
        else if !depth > 0 then
          if not (b = 32 || b = 10 || b = 9) then text_item := true)
      lines.(i)
  done;
  if !text_item then incr items;
  !items

(* P under section 5.7: invariants plus observations plus val inv conjuncts *)
let derive_properties text =
  let lines = Array.of_list (H.split "\n" text) in
  let invariants = ref 0 and observations = ref 0 and bundle = ref 0 in
  let i = ref 0 in
  while !i < Array.length lines do
    let line = H.trim lines.(!i) in
    if H.starts_kw line "invariant" then incr invariants
    else if H.starts_kw line "observation" then incr observations
    else if H.starts_kw line "val inv" then
      if H.contains "= and {" line then begin
        bundle := !bundle + conjuncts lines !i;
        i := block_end lines !i
      end
      else incr bundle;
    incr i
  done;
  !invariants + !observations + !bundle

type markers = {
  temporal : int;
  modules : int;
  imports : int;
  vars : int;
  init : bool;
  step : bool;
  params : int;
  consts : int;
  assumes : int;
  nullary : int;
  pdef : int;
  pval : int;
  valset : int;
  runs : int;
  list_ : bool;
  universe : bool;
  collect : int;
  collnames : string list;
  arithnames : string list;
  lambda : bool;
  range : bool;
  arith : bool;
  setelem : bool;
  stropen : bool;
  maplit : bool;
  nestedany : int;
  p : int;
}

(* marker struct for one corpus file (comment-stripped) *)
let scan path =
  let text = strip_comments (H.read_file path) in
  let decls = decl_lines text in
  let act name =
    List.exists
      (fun (kw, line) ->
        kw = "action" && H.starts_kw (H.trim (H.sub_from line 6)) name)
      decls
  in
  let rtypes = record_type_names decls in
  let params = ref 0 and nullary = ref 0 and pdef = ref 0 in
  let pval = ref 0 and valset = ref 0 in
  List.iter
    (fun (kw, line) ->
      if kw = "invariant" || kw = "observation" || kw = "val" then
        if param_decl line then incr params;
      if nullary_def line then incr nullary;
      if kw = "def" then incr pdef;
      if kw = "val" then begin
        incr pval;
        if H.contains "Set(" line then incr valset
      end)
    decls;
  let coll_ops =
    [ ("filter", "(filter("); ("map", "(map("); ("fold", "(fold(");
      ("exists", "(exists("); ("forall", "(forall("); ("size", "(size(");
      ("union", ".union("); ("intersect", ".intersect(");
      ("difference", ".difference("); ("exclude", ".exclude(");
      ("powerset", ".powerset("); ("flatten", ".flatten(");
      ("subseteq", ".subseteq(") ]
  in
  let coll_names =
    List.filter_map
      (fun (lbl, pat) -> if H.contains pat text then Some lbl else None)
      coll_ops
  in
  let arith_names =
    List.filter_map
      (fun (lbl, pat) -> if H.contains pat text then Some lbl else None)
      [ ("/", " / "); ("%", " % "); ("^", "^") ]
  in
  let lines = Array.of_list (H.split "\n" text) in
  let nestedany = ref 0 and li = ref 0 in
  while !li < Array.length lines do
    let line = H.trim lines.(!li) in
    if
      H.starts_kw line "action"
      && H.contains "all {" line
      && not (H.contains "action init" line)
    then begin
      let last = block_end lines !li in
      let block_text =
        H.join (Array.to_list (Array.sub lines !li (last - !li + 1))) " "
      in
      if H.contains "any {" block_text then incr nestedany
    end;
    incr li
  done;
  let setelem =
    H.contains "Set[int]" text || H.contains "Set[Set[" text
    || List.exists (fun r -> H.contains ("Set[" ^ r ^ "]") text) rtypes
  in
  {
    temporal = count_kind decls "temporal";
    modules = count_kind decls "module";
    imports =
      count_kind decls "import" + count_kind decls "export"
      + count_kind decls "instance";
    vars = count_kind decls "var";
    init = act "init";
    step = act "step";
    params = !params;
    consts = count_kind decls "const";
    assumes = count_kind decls "assume";
    nullary = !nullary;
    pdef = !pdef;
    pval = !pval;
    valset = !valset;
    runs = count_kind decls "run";
    list_ = H.contains "List[" text;
    universe =
      H.contains ".to(" text
      && (H.contains ".oneOf(" text || H.contains ".map(" text
          || H.contains ".forall(" text || H.contains ".exists(" text);
    collect = List.length coll_names;
    collnames = coll_names;
    arithnames = arith_names;
    lambda = H.contains "=>" text;
    range = H.contains ".to(" text;
    arith = H.contains " / " text || H.contains " % " text || H.contains "^" text;
    setelem;
    stropen = H.contains "str ->" text;
    maplit = H.contains "Map(" text;
    nestedany = !nestedany;
    p = derive_properties text;
  }

(* comma-joined marker labels for a derived note, or - when empty *)
let op_list xs = if xs = [] then "-" else String.concat "," xs

(* the derived (verdict, code, note) under the section 9.2 rank rule *)
let derive m =
  if m.temporal > 0 then
    ("refuse", "R-TEMPORAL", "temporal declarations=" ^ string_of_int m.temporal)
  else if m.imports > 0 || m.modules > 1 then
    ( "refuse",
      "R-MODULE",
      "modules=" ^ string_of_int m.modules ^ " import/export/instance="
      ^ string_of_int m.imports )
  else if m.vars = 0 || (not m.init) || not m.step then
    ( "refuse",
      "R-NO-MACHINE",
      "vars=" ^ string_of_int m.vars ^ " init=" ^ string_of_bool m.init
      ^ " step=" ^ string_of_bool m.step )
  else if m.params > 0 then
    ( "refuse",
      "R-PARAM",
      "parameterised properties=" ^ string_of_int m.params )
  else if m.consts > 0 then
    ("refuse", "R-CONST", "const declarations=" ^ string_of_int m.consts)
  else if m.assumes > 0 then
    ("refuse", "R-ASSUME", "assume declarations=" ^ string_of_int m.assumes)
  else if m.list_ then ("refuse", "R-TYPE-LIST", "List[T]")
  else if m.universe then
    ("refuse", "R-EXPR-UNIVERSE", "constructed-range draw (.to with .oneOf or .map)")
  else if m.collect > 0 || m.lambda then
    ( "refuse",
      "R-EXPR-COLLECTION",
      "collection op or lambda; ops=" ^ op_list m.collnames ^ " lambda="
      ^ string_of_bool m.lambda )
  else if m.range then ("refuse", "R-EXPR-RANGE", ".to outside a draw")
  else if m.arith then
    ( "refuse",
      "R-EXPR-ARITH",
      "arithmetic operator; ops=" ^ op_list m.arithnames )
  else if m.setelem then
    ("refuse", "R-TYPE-SET-ELEM", "Set of record/int/set element")
  else if m.stropen then ("refuse", "R-TYPE-STR-OPEN", "str map key")
  else if m.maplit then ("refuse", "R-CONSTRUCT", "Map literal")
  else if m.pdef > 0 then
    ("refuse", "R-CONSTRUCT", "plain def declarations=" ^ string_of_int m.pdef)
  else if m.nestedany > 0 then
    ( "refuse",
      "R-CONSTRUCT",
      "nested disjunctive group in action body; any=" ^ string_of_int m.nestedany )
  else ("emit", "-", "")

(* the first integer at or after index i, or -1 *)
let digits_after text i =
  let n = String.length text in
  let j = ref i in
  while
    !j < n
    && not
         (let b = Char.code text.[!j] in
          b >= 48 && b <= 57)
  do
    incr j
  done;
  let started = ref false and v = ref 0 in
  while
    !j < n
    &&
    let b = Char.code text.[!j] in
    b >= 48 && b <= 57
  do
    started := true;
    v := (!v * 10) + (Char.code text.[!j] - 48);
    incr j
  done;
  if !started then !v else -1

(* length of the digit run starting at index i, 0 when there is none *)
let number_run text i =
  let n = String.length text in
  let j = ref i in
  while
    !j < n
    &&
    let b = Char.code text.[!j] in
    b >= 48 && b <= 57
  do
    incr j
  done;
  !j - i

(* the integer stated after a tag such as `R-MODULE` in the caption *)
let stated_count text tag =
  match H.find_opt tag text with
  | None -> -1
  | Some i -> digits_after text (i + String.length tag)

(* sum of the integers in a P cell *)
let note_p cell =
  let n = String.length cell in
  let sum = ref 0 and i = ref 0 in
  while !i < n do
    let run = number_run cell !i in
    if run = 0 then incr i
    else begin
      sum := !sum + digits_after cell !i;
      i := !i + run
    end
  done;
  !sum

(* the table caption paragraph, from its header line to the next blank line *)
let caption_line text =
  let lines = H.split "\n" text in
  let out = Buffer.create 256 in
  let i = ref 0 and started = ref false and done_ = ref false in
  let len = List.length lines in
  let arr = Array.of_list lines in
  while (not !done_) && !i < len do
    let line = arr.(!i) in
    if !started then
      if H.trim line = "" then done_ := true
      else begin
        Buffer.add_string out (H.trim line);
        Buffer.add_char out ' '
      end
    else if H.contains "Table caption. Counts:" line then begin
      started := true;
      Buffer.add_string out (H.trim line);
      Buffer.add_char out ' '
    end;
    incr i
  done;
  H.trim (Buffer.contents out)

(* paths whose comment-stripped text carries pat *)
let carrier_files pairs pat =
  List.filter_map
    (fun (p, text) -> if H.contains pat text then Some p else None)
    pairs

(* true when cell is a backticked 64-hex-digit digest *)
let digest_cell cell =
  if String.length cell <> 66 then false
  else begin
    let ok = ref (cell.[0] = '`' && cell.[65] = '`') in
    let i = ref 1 in
    while !ok && !i < 65 do
      let b = Char.code cell.[!i] in
      if not ((b >= 48 && b <= 57) || (b >= 97 && b <= 102)) then ok := false;
      incr i
    done;
    !ok
  end

(* sha256 of a file, measured from its bytes *)
let measured_digest file = Hdigest.sha256_file file

(* true when one section 9.4 row's stated digest matches the file's bytes *)
let digest_row_ok root cells =
  match cells with
  | spec0 :: cell :: _ ->
      let spec = H.trim_chars spec0 "`" in
      let stated = H.trim_chars cell "`" in
      if digest_cell cell then begin
        let measured = measured_digest (root ^ "/" ^ spec) in
        if stated = measured then true
        else begin
          Printf.printf "FAIL 9.4 digest %s stated=%s measured=%s\n" spec stated
            measured;
          false
        end
      end
      else begin
        Printf.printf "FAIL 9.4 digest cell for %s is not 64 hex digits: %s\n"
          spec stated;
        false
      end
  | _ -> false

(* the directory part of a path, "." when the path names no directory *)
let _dirname p =
  let parts = H.split "/" p in
  if List.length parts > 1 then
    H.join
      (List.filteri (fun i _ -> i < List.length parts - 1) parts)
      "/"
  else "."


(* true when the table, its caption and the derived cells all agree *)
let run_check root req =
  let files = Array.of_list (walk root) in
  let text = H.read_file req in
  let rows = table_rows text in
  let ok = ref true in
  let table : (string, string list) Hashtbl.t = Hashtbl.create 128 in
  List.iter
    (fun r ->
      let path = List.nth_opt r 0 in
      let verdict = List.nth_opt r 1 in
      let code = List.nth_opt r 2 in
      match code with
      | None ->
          Printf.printf "FAIL row malformed: %s\n" (H.join r " | ");
          ok := false
      | Some code ->
          let path = Option.get path in
          if Hashtbl.mem table path then begin
            Printf.printf "FAIL duplicate row: %s\n" path;
            ok := false
          end;
          Hashtbl.replace table path r;
          let verdict = Option.value verdict ~default:"" in
          if not (verdict = "emit" || verdict = "refuse") then begin
            Printf.printf "FAIL bad verdict %s for %s\n" verdict path;
            ok := false
          end;
          if verdict = "refuse" then begin
            if not (member code codes) then begin
              Printf.printf "FAIL unknown refusal code %s for %s\n" code path;
              ok := false
            end
          end;
          if verdict = "emit" then
            if code <> "-" then begin
              Printf.printf "FAIL emit row carries a code: %s\n" path;
              ok := false
            end)
    rows;
  Array.iter
    (fun f ->
      if not (Hashtbl.mem table f) then begin
        Printf.printf "FAIL corpus entry with no table row: %s\n" f;
        ok := false
      end)
    files;
  List.iter
    (fun path ->
      if not (Array.exists (( = ) path) files) then begin
        Printf.printf "FAIL table row with no corpus entry: %s\n" path;
        ok := false
      end)
    (List.sort String.compare
       (Hashtbl.fold (fun k _ acc -> k :: acc) table []));
  let counts : (string, int) Hashtbl.t = Hashtbl.create 32 in
  Hashtbl.iter
    (fun _ row ->
      let verdict = List.nth row 1 in
      let code = List.nth row 2 in
      if verdict = "refuse" then
        Hashtbl.replace counts code
          (1 + Option.value (Hashtbl.find_opt counts code) ~default:0))
    table;
  let emits = ref 0 in
  Hashtbl.iter
    (fun _ row -> if List.nth row 1 = "emit" then incr emits)
    table;
  Printf.printf "entries: corpus=%d table=%d\n" (Array.length files)
    (Hashtbl.length table);
  let group_real = ref 0 and group_third = ref 0 and group_synth = ref 0 in
  Array.iter
    (fun f ->
      if H.has_prefix "real/" f then incr group_real
      else if H.has_prefix "third-party/" f then incr group_third
      else if H.has_prefix "synthetic/" f then incr group_synth)
    files;
  Printf.printf "groups real=%d third-party=%d synthetic=%d\n" !group_real
    !group_third !group_synth;
  Printf.printf "verdicts: emit=%d refuse=%d\n" !emits
    (Hashtbl.length table - !emits);
  List.iter
    (fun c ->
      Printf.printf "code %s = %d\n" c
        (Option.value (Hashtbl.find_opt counts c) ~default:0))
    (List.sort String.compare
       (Hashtbl.fold (fun k _ acc -> k :: acc) counts []));

  (* The derivation leg: every table cell is recomputed from the file markers. *)
  let pairs = ref [] in
  let derived_emits = ref 0 and derived_diffs = ref 0 in
  let note_rows = ref 0 and note_diffs = ref 0 in
  let derived_counts : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let run_carriers = ref 0 and valset_carriers = ref 0 and pdef_carriers = ref 0 in
  Array.iter
    (fun f ->
      let full = root ^ "/" ^ f in
      let m = scan full in
      if m.runs > 0 then incr run_carriers;
      if m.valset > 0 then incr valset_carriers;
      if m.pdef > 0 then incr pdef_carriers;
      if m.pdef > 0 || m.pval > 0 || m.runs > 0 then
        Printf.printf "MARKER %s def=%d val=%d run=%d valset=%d\n" f m.pdef
          m.pval m.runs m.valset;
      pairs := (f, strip_comments (H.read_file full)) :: !pairs;
      let d = derive m in
      match Hashtbl.find_opt table f with
      | None -> ()
      | Some row ->
          let verdict = List.nth row 1 in
          let code = List.nth row 2 in
          let note = List.nth_opt row 3 in
          let d_verdict, d_code, d_note = d in
          if verdict <> d_verdict || code <> d_code then begin
            Printf.printf "DIFF %s table=%s/%s derived=%s/%s (%s)\n" f verdict
              code d_verdict d_code d_note;
            incr derived_diffs
          end;
          if d_verdict = "emit" then begin
            incr derived_emits;
            let derived_p = m.p in
            let stated_p = note_p (Option.value note ~default:"") in
            if derived_p <> stated_p then begin
              Printf.printf "P-DIFF %s derived=%d table=%d\n" f derived_p
                stated_p;
              ok := false
            end
          end;
          if d_verdict = "refuse" then begin
            Hashtbl.replace derived_counts d_code
              (1 + Option.value (Hashtbl.find_opt derived_counts d_code) ~default:0);
            incr note_rows;
            let stated_note = Option.value note ~default:"" in
            if stated_note <> d_note then begin
              Printf.printf "NOTE-DIFF %s table=%s derived=%s\n" f stated_note
                d_note;
              incr note_diffs
            end
          end)
    files;
  Printf.printf "DERIVE rows=%d diff=%d emit=%d\n" (Array.length files)
    !derived_diffs !derived_emits;
  Printf.printf "NOTE rows=%d diff=%d\n" !note_rows !note_diffs;
  if !derived_diffs > 0 || !note_diffs > 0 then ok := false;

  (* The caption's counts are the derived counts, not a curated copy. *)
  let caption = caption_line text in
  if caption = "" then begin
    Printf.printf "FAIL table caption missing\n";
    ok := false
  end
  else begin
    let stated_emit = stated_count caption "Counts:" in
    let stated_refuse = stated_count caption "`refuse`" in
    if stated_emit <> !derived_emits then begin
      Printf.printf "FAIL caption emit=%d derived=%d\n" stated_emit
        !derived_emits;
      ok := false
    end;
    if stated_refuse <> Array.length files - !derived_emits then begin
      Printf.printf "FAIL caption refuse=%d derived=%d\n" stated_refuse
        (Array.length files - !derived_emits);
      ok := false
    end;
    if stated_emit + stated_refuse <> Array.length files then begin
      Printf.printf "FAIL caption total=%d corpus=%d\n"
        (stated_emit + stated_refuse)
        (Array.length files);
      ok := false
    end;
    List.iter
      (fun c ->
        let stated = stated_count caption ("`" ^ c ^ "`") in
        let derived = Option.value (Hashtbl.find_opt derived_counts c) ~default:0 in
        if stated <> derived then begin
          Printf.printf "FAIL caption %s stated=%d derived=%d\n" c stated derived;
          ok := false
        end)
      codes
  end;

  (* Section 9.4 digest cells are recomputed from the corpus file bytes. *)
  let digest_rows = ref 0 and in_94 = ref false in
  List.iter
    (fun line ->
      let t = H.trim line in
      if H.has_prefix "### 9.4" t then in_94 := true
      else if H.has_prefix "## " t then in_94 := false;
      if !in_94 then begin
        let cs = trim_pipes t in
        if H.has_prefix "| `" t && List.length cs = 2 then begin
          incr digest_rows;
          if not (digest_row_ok root cs) then ok := false
        end
      end)
    (H.split "\n" text);
  if !digest_rows <> 3 then begin
    Printf.printf "FAIL section 9.4 states %d digest rows, expected 3\n"
      !digest_rows;
    ok := false
  end;
  Printf.printf "DIGEST rows=%d\n" !digest_rows;

  (* AC-7's zero codes. *)
  List.iter
    (fun (c, fixture) ->
      let n = Option.value (Hashtbl.find_opt derived_counts c) ~default:0 in
      if n <> 0 then begin
        Printf.printf "FAIL code %s has a corpus instance (%d); AC-7 needs no fixture\n"
          c n;
        ok := false
      end;
      if not (H.contains fixture text) then begin
        Printf.printf "FAIL fixture paragraph does not name %s for %s\n" fixture c;
        ok := false
      end)
    [ ("R-CONST", "test/refusals/const.qnt");
      ("R-ASSUME", "test/refusals/assume.qnt");
      ("R-EXPR-RANGE", "test/refusals/range.qnt");
      ("R-EXPR-ARITH", "test/refusals/arith.qnt");
      ("R-COMPANION-MISSING", "test/refusals/companion-missing.qnt");
      ("R-RUN", "test/refusals/run.qnt");
      ("R-VAL-SET", "test/refusals/prop-value.qnt");
      ("R-VAL-UNSELECTED", "test/refusals/unselected-val.qnt") ];
  if Option.value (Hashtbl.find_opt derived_counts "R-CONSTRUCT") ~default:0 < 1
  then begin
    Printf.printf "FAIL R-CONSTRUCT has no corpus instance\n";
    ok := false
  end;
  if not (H.contains "test/refusals/construct.qnt" text) then begin
    Printf.printf "FAIL fixture paragraph does not name %s for R-CONSTRUCT\n"
      "test/refusals/construct.qnt";
    ok := false
  end;
  let repo_root = "." in
  let anyinit_fixture = "test/refusals/disjunctive-init.qnt" in
  if not (H.contains anyinit_fixture text) then begin
    Printf.printf "FAIL fixture paragraph does not name %s for the disjunctive init\n"
      anyinit_fixture;
    ok := false
  end;
  let anyinit_path = repo_root ^ "/" ^ anyinit_fixture in
  if not (Sys.file_exists anyinit_path) then begin
    Printf.printf "FAIL fixture %s is missing\n" anyinit_fixture;
    ok := false
  end
  else if not (H.contains "action init = any {" (H.read_file anyinit_path)) then begin
    Printf.printf "FAIL fixture %s does not carry the disjunctive init shape\n"
      anyinit_fixture;
    ok := false
  end;
  let nested_fixture = "test/refusals/nested-disjunction.qnt" in
  if not (H.contains nested_fixture text) then begin
    Printf.printf
      "FAIL fixture paragraph does not name %s for the nested disjunction\n"
      nested_fixture;
    ok := false
  end;
  let nested_path = repo_root ^ "/" ^ nested_fixture in
  if not (Sys.file_exists nested_path) then begin
    Printf.printf "FAIL fixture %s is missing\n" nested_fixture;
    ok := false
  end
  else if not (H.contains "any {" (H.read_file nested_path)) then begin
    Printf.printf "FAIL fixture %s does not carry the nested disjunctive shape\n"
      nested_fixture;
    ok := false
  end;

  (* Carrier table: measured sets behind the prose counts. *)
  let pairs = List.rev !pairs in
  Printf.printf "carrier run count=%d\n" !run_carriers;
  Printf.printf "carrier val-set count=%d\n" !valset_carriers;
  Printf.printf "carrier plain-def count=%d\n" !pdef_carriers;
  List.iter
    (fun (lbl, pat) ->
      let c = carrier_files pairs pat in
      Printf.printf "carrier %s count=%d\n" lbl (List.length c))
    [ ("division", " / "); ("modulo", " % "); ("power", "^");
      ("range-to", ".to("); ("subseteq", "subseteq");
      ("map-literal", "Map("); ("contains-method", ".contains(");
      ("in-method", ".in("); ("const", "const ");
      ("assume", "assume ") ];

  (* Declarations the accepted subset admits but the table does not count. *)
  let nullary_total = ref 0 in
  List.iter
    (fun (f, t) ->
      let n = ref 0 in
      List.iter
        (fun raw -> if nullary_def (H.trim raw) then incr n)
        (H.split "\n" t);
      if !n > 0 then
        match Hashtbl.find_opt table f with
        | Some row when List.nth row 1 = "emit" ->
            nullary_total := !nullary_total + !n;
            Printf.printf "nullary-def %s count=%d\n" f !n
        | _ -> ())
    pairs;
  Printf.printf "nullary-def emit-total=%d\n" !nullary_total;
  !ok

(* entry point: args are the user arguments after the subcommand name *)
let run args =
  let flags = List.filter (fun a -> H.has_prefix "--" a) args in
  let pos = List.filter (fun a -> not (H.has_prefix "--" a)) args in
  let env name = Sys.getenv_opt name in
  let corpus_root =
    match pos with
    | p0 :: _ -> p0
    | [] -> (
        match env "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let req_path =
    match pos with
    | _ :: p1 :: _ -> p1
    | _ -> (
        match env "QOCQ_CONTRACT" with
        | Some p -> p
        | None -> failwith "QOCQ_CONTRACT is not set")
  in
  if List.mem "--notes" flags then begin
    List.iter
      (fun f ->
        let m = scan (corpus_root ^ "/" ^ f) in
        let d = derive m in
        let dv, _, dn = d in
        if dv = "refuse" then Printf.printf "NOTE %s %s\n" f dn)
      (walk corpus_root);
    print_string "END-MARKER-CENSUS\n";
    0
  end
  else begin
    Printf.printf "CENSUS requirements=%s corpus=%s\n" req_path corpus_root;
    let ok = run_check corpus_root req_path in
    print_string (if ok then "RESULT: pass\n" else "RESULT: fail\n");
    print_string "END-MARKER-CENSUS\n";
    if ok then 0 else 1
  end
