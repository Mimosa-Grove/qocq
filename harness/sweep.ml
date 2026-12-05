(* The corpus classification sweep. Licence: AGPL-3.0-or-later.
   Why: one pass classifies every corpus entry and prints the classification
   table the golden suite compares. *)

module H = Hutil

(* sh-quote: backslash, quote, dollar and backtick escaped, then wrapped
   in double quotes. Every pattern is replaced left to right. *)
let replace_all pat repl s =
  let pl = String.length pat and n = String.length s in
  if pl = 0 then s
  else begin
    let b = Buffer.create n in
    let i = ref 0 in
    while !i < n do
      if !i + pl <= n && String.sub s !i pl = pat then begin
        Buffer.add_string b repl;
        i := !i + pl
      end
      else begin
        Buffer.add_char b s.[!i];
        incr i
      end
    done;
    Buffer.contents b
  end

let sh_quote s =
  let s = replace_all "\\" "\\\\" s in
  let s = replace_all "\"" "\\\"" s in
  let s = replace_all "$" "\\$" s in
  let s = replace_all "`" "\\`" s in
  "\"" ^ s ^ "\""

(* table row cells, trimmed, empty cells dropped *)
let trim_pipes line =
  List.filter (fun c -> c <> "") (List.map H.trim (H.split "|" line))

(* expected-result rows: the corpus paths only *)
let table_rows text =
  List.filter_map
    (fun line ->
      let t = H.trim line in
      if H.has_prefix "| real/" t || H.has_prefix "| synthetic/" t
         || H.has_prefix "| third-party/" t
      then Some (trim_pipes t)
      else None)
    (H.split "\n" text)

(* classifier output as (verdict, code), or ("error", raw) when short *)
let classify qocq path =
  let out = Hosts.sh_capture (qocq ^ " classify " ^ sh_quote path) in
  let cells = H.split "\t" (H.trim out) in
  if List.length cells >= 3 then (List.nth cells 1, List.nth cells 2)
  else ("error", out)

let nth_default xs i =
  match List.nth_opt xs i with Some x -> x | None -> ""

let run args =
  let root =
    match args with
    | p0 :: _ -> p0
    | [] -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let req_path =
    match args with
    | _ :: p1 :: _ -> p1
    | _ -> (
        match Sys.getenv_opt "QOCQ_CONTRACT" with
        | Some p -> p
        | None -> failwith "QOCQ_CONTRACT is not set")
  in
  let qocq =
    match args with
    | _ :: _ :: p2 :: _ -> p2
    | _ -> "_build/default/bin/main.exe"
  in
  let rows = table_rows (H.read_file req_path) in
  let mismatches = ref 0 in
  let tsv = ref [ "path\tverdict\tcode" ] in
  List.iter
    (fun row ->
      let rel = nth_default row 0 in
      let want_verdict = nth_default row 1 in
      let want_code = nth_default row 2 in
      let path = root ^ "/" ^ rel in
      let got_verdict, got_code = classify qocq path in
      tsv := !tsv @ [ rel ^ "\t" ^ got_verdict ^ "\t" ^ got_code ];
      if not (got_verdict = want_verdict && got_code = want_code) then begin
        incr mismatches;
        Printf.printf "SWEEP-MISMATCH %s want=%s/%s got=%s/%s\n" rel want_verdict
          want_code got_verdict got_code
      end)
    rows;
  H.write_file "sweep.tsv" (H.join !tsv "\n" ^ "\n");
  Printf.printf "SWEEP rows=%d mismatches=%d\n" (List.length rows) !mismatches;
  if !mismatches = 0 then begin
    print_string "RESULT: pass\n";
    print_string "END-MARKER-SWEEP pass\n";
    0
  end
  else begin
    print_string "RESULT: fail\n";
    print_string "END-MARKER-SWEEP fail\n";
    1
  end
