(* Ports of the pin and digest gates. Licence: AGPL-3.0-or-later.
   Why: the revision pin, the instrument manifest, the emitted-pin refusals,
   the specification set and the corpus provenance. *)

module H = Hutil

let marker = "Revision pin: sha256 `"

let first_arg = function x :: _ -> Some x | [] -> None

let arg_or_env args name =
  match first_arg args with
  | Some x -> x
  | None -> (
      match Sys.getenv_opt name with
      | Some v -> v
      | None -> raise (Failure (name ^ " is not set")))

(* sh-quote: single-quote the string, escaping an embedded quote. *)
let shq s = "'" ^ H.join (H.split "'" s) "'\\''" ^ "'"

let replace_all pat repl s =
  let pl = String.length pat and n = String.length s in
  if pl = 0 then s
  else begin
    let b = Buffer.create n in
    let i = ref 0 and go = ref true in
    while !go do
      match H.find_from pat s !i with
      | Some j ->
          Buffer.add_string b (String.sub s !i (j - !i));
          Buffer.add_string b repl;
          i := j + pl
      | None ->
          Buffer.add_string b (String.sub s !i (n - !i));
          go := false
    done;
    Buffer.contents b
  end

let hex_byte b = (b >= 48 && b <= 57) || (b >= 97 && b <= 102)

let digest_of path = H.sub (Hdigest.sha256_file path) 0 64

(* The stated pin and the one re-derived from the bytes with the digest
   replaced by PIN. *)
let recompute_pin text i =
  let start = i + String.length marker in
  let digest = H.sub text start (start + 64) in
  let pinned = H.sub text 0 start ^ "PIN" ^ H.sub_from text (start + 64) in
  let tmp = "/tmp/qocq-pin-" ^ Hosts.unique () in
  H.write_file tmp pinned;
  let out = Hosts.sh_capture ("sha256sum " ^ shq tmp) in
  Hosts.rm tmp;
  if String.length out < 64 then raise (Failure "sha256sum produced no digest");
  (start, digest, H.sub out 0 64)

let check_pin file =
  let text = H.read_file file in
  let i =
    match H.find_opt marker text with
    | Some i -> i
    | None -> raise (Failure (file ^ ": no revision pin line"))
  in
  let start = i + String.length marker in
  let digest = H.sub text start (start + 64) in
  String.iter
    (fun c ->
      if not (hex_byte (Char.code c)) then
        raise (Failure (file ^ ": pin is not 64 hex digits")))
    digest;
  let _, digest, recomputed = recompute_pin text i in
  Printf.printf "stated=%s\n" digest;
  Printf.printf "recomputed=%s\n" recomputed;
  let ok = digest = recomputed in
  Printf.printf "END-MARKER-PIN match=%s\n" (if ok then "yes" else "no");
  ok

let check_manifest dir =
  let manifest = dir ^ "/instruments.jdn" in
  if not (Hosts.exists manifest) then begin
    Printf.printf "PIN FAIL manifest missing: %s\n" manifest;
    false
  end
  else begin
    let data = Jdn.parse_file manifest in
    let entries = Jdn.get_list data "instruments" in
    let ok = ref true and n = ref 0 in
    List.iter
      (fun e ->
        incr n;
        let rel = Jdn.get_str e "path" in
        let stated = Jdn.get_str e "sha256" in
        let full = dir ^ "/" ^ rel in
        if not (Hosts.exists full) then begin
          Printf.printf "PIN FAIL %s: file missing\n" rel;
          ok := false
        end
        else if String.length stated <> 64 then begin
          Printf.printf "PIN FAIL %s: digest is not 64 hex digits\n" rel;
          ok := false
        end
        else begin
          let measured = digest_of full in
          if measured = stated then
            Printf.printf "PIN %s sha256=%s ok\n" rel stated
          else begin
            Printf.printf "PIN FAIL %s stated=%s measured=%s\n" rel stated
              measured;
            ok := false
          end
        end)
      entries;
    Printf.printf "PIN entries=%d\n" !n;
    if !n = 0 then begin
      print_string "PIN FAIL manifest has no entries\n";
      ok := false
    end;
    Printf.printf "END-MARKER-PIN-MANIFEST match=%s\n"
      (if !ok then "yes" else "no");
    !ok
  end

let run_pin_check args =
  let path = arg_or_env args "QOCQ_CONTRACT" in
  let rev_ok = check_pin path in
  let man_ok = check_manifest (Sys.getcwd ()) in
  if rev_ok && man_ok then 0 else 1

let run_pin_gate args =
  let qocq =
    match first_arg args with
    | Some x -> x
    | None -> "_build/default/bin/main.exe"
  in
  let dir = "/tmp/qocq-pin-gate-" ^ Hosts.unique () in
  Hosts.mkdir dir;
  let failures = ref [] in
  let add_fail f = failures := f :: !failures in
  let copy from to_ = H.write_file to_ (H.read_file from) in
  copy "test/fixtures/invariant-basics.qnt" (dir ^ "/invariant-basics.qnt");
  copy "test/golden/invariant_basics.v" (dir ^ "/invariant_basics.v");
  copy "test/golden/invariant_basics.pin" (dir ^ "/invariant_basics.pin");
  copy "test/golden/invariant_basics.report"
    (dir ^ "/invariant_basics.report");
  let check extra =
    let log = dir ^ "/check.log" in
    let cmd =
      qocq ^ " emit --check " ^ extra ^ " --out " ^ shq dir ^ " "
      ^ shq (dir ^ "/invariant-basics.qnt") ^ " > " ^ shq log ^ " 2>&1"
    in
    let rc = Hosts.sh cmd in
    (H.read_file log, rc)
  in
  let expect_code out code what =
    if H.find_opt code out = None then
      add_fail (what ^ ": expected " ^ code ^ " in " ^ out)
  in
  copy "test/refusals/pin-moved.pin" (dir ^ "/invariant_basics.pin");
  let out1, rc1 = check "" in
  expect_code out1 "PIN-STATEMENT-MOVED" "moved pin";
  if rc1 = 0 then
    add_fail ("moved pin: expected non-zero exit, got " ^ string_of_int rc1);
  copy "test/refusals/pin-missing.pin" (dir ^ "/invariant_basics.pin");
  let out2, rc2 = check "" in
  expect_code out2 "PIN-MISSING" "missing pin";
  if rc2 = 0 then
    add_fail ("missing pin: expected non-zero exit, got " ^ string_of_int rc2);
  copy "test/golden/invariant_basics.pin" (dir ^ "/invariant_basics.pin");
  let v_path = dir ^ "/invariant_basics.v" in
  let v = H.read_file v_path in
  H.write_file v_path
    (replace_all "Reachable s -> capacityNonNegative s."
       "Reachable s -> servedBound s." v);
  let out3, rc3 = check "" in
  expect_code out3 "PIN-STATEMENT-MOVED" "hand-edited statement";
  if rc3 = 0 then
    add_fail
      ("hand-edited statement: expected non-zero exit, got "
      ^ string_of_int rc3);
  let sdir = dir ^ "/strengthened" in
  Hosts.mkdir sdir;
  copy "test/refusals/companion-missing.qnt"
    (dir ^ "/companion-missing.qnt");
  copy "test/refusals/companion-missing-strength.qnt"
    (dir ^ "/companion-missing-strength.qnt");
  List.iter
    (fun f -> copy ("test/strengthened/" ^ f) (sdir ^ "/" ^ f))
    (Hosts.dir "test/strengthened");
  let spin = H.read_file (sdir ^ "/companion_missing.pin") in
  let scells = H.split " " (H.trim spin) in
  let cell1 = List.nth scells 1 in
  let first =
    if String.length cell1 > 0 && cell1.[0] = '0' then "1" else "0"
  in
  let sflip = first ^ H.sub_from cell1 1 in
  H.write_file (sdir ^ "/companion_missing.pin")
    (List.nth scells 0 ^ " " ^ sflip ^ "\n");
  let slog = dir ^ "/strengthened-check.log" in
  let src =
    Hosts.sh
      (qocq ^ " emit --check --strengthen "
      ^ shq (dir ^ "/companion-missing-strength.qnt")
      ^ " --out " ^ shq sdir ^ " "
      ^ shq (dir ^ "/companion-missing.qnt")
      ^ " > " ^ shq slog ^ " 2>&1")
  in
  let sout = H.read_file slog in
  expect_code sout "PIN-STATEMENT-MOVED" "strengthened pin";
  if src = 0 then
    add_fail
      ("strengthened pin: expected non-zero exit, got " ^ string_of_int src);
  List.iter
    (fun f ->
      let p = dir ^ "/" ^ f in
      if Hosts.exists p && not (Hosts.is_dir p) then Hosts.rm p)
    (Hosts.dir dir);
  List.iter (fun f -> Hosts.rm (sdir ^ "/" ^ f)) (Hosts.dir sdir);
  Hosts.rmdir sdir;
  Hosts.rmdir dir;
  if !failures = [] then begin
    print_string
      "PIN-GATE moved=refused missing=refused edit=refused \
       strengthened=refused\n";
    print_string "END-MARKER-PIN-GATE pass\n";
    0
  end
  else begin
    List.iter
      (fun f -> Printf.printf "PIN-GATE-FAIL %s\n" f)
      (List.rev !failures);
    print_string "END-MARKER-PIN-GATE fail\n";
    1
  end

let run_spec_set _args =
  let dir =
    match Sys.getenv_opt "SPEC_SET_DIR" with
    | Some d -> d
    | None -> raise (Failure "SPEC_SET_DIR is not set")
  in
  let manifest_path = "spec-set.jdn" in
  let failures = ref [] in
  let add_fail f = failures := f :: !failures in
  let check_manifest () =
    if not (Hosts.exists manifest_path) then
      add_fail ("manifest missing: " ^ manifest_path)
    else begin
      let data = Jdn.parse_file manifest_path in
      let files = Jdn.get_list data "files" in
      let commit =
        match Jdn.field data "set-commit" with
        | Some (Jdn.Str s) -> s
        | Some (Jdn.Sym s) -> s
        | _ -> "-"
      in
      Printf.printf "SPEC-SET commit=%s files=%d\n" commit
        (List.length files);
      List.iter
        (fun entry ->
          let rel = Jdn.get_str entry "path" in
          let stated = Jdn.get_str entry "sha256" in
          let full = dir ^ "/" ^ rel in
          if not (Hosts.exists full) then
            add_fail (rel ^ ": file missing at " ^ full)
          else if digest_of full <> stated then
            add_fail (rel ^ ": digest differs from " ^ stated))
        files
    end
  in
  if not (Hosts.is_dir dir) then begin
    add_fail ("specification-set directory absent: " ^ dir);
    List.iter
      (fun f -> Printf.printf "SPEC-SET-FAIL %s\n" f)
      (List.rev !failures);
    print_string "END-MARKER-SPEC-SET fail\n";
    1
  end
  else begin
    check_manifest ();
    let gate_log = "/tmp/qocq-spec-gate-" ^ Hosts.unique () ^ ".log" in
    let gate_rc =
      Hosts.sh
        ("cd " ^ shq dir ^ " && ./scripts/spec-gate.sh > " ^ shq gate_log
       ^ " 2>&1")
    in
    let gate_out = H.read_file gate_log in
    Hosts.rm gate_log;
    Printf.printf "SPEC-SET gate rc=%d\n" gate_rc;
    if not (gate_rc = 0 && H.find_opt "SPEC-GATE: pass" gate_out <> None)
    then add_fail "the spec gate did not print SPEC-GATE: pass";
    if !failures = [] then begin
      print_string "END-MARKER-SPEC-SET pass\n";
      0
    end
    else begin
      List.iter
        (fun f -> Printf.printf "SPEC-SET-FAIL %s\n" f)
        (List.rev !failures);
      print_string "END-MARKER-SPEC-SET fail\n";
      1
    end
  end

let run_verify_corpus args =
  let root =
    match first_arg args with
    | Some r -> r
    | None -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some r -> r
        | None -> raise (Failure "CORPUS_ROOT is not set"))
  in
  let provenance = root ^ "/PROVENANCE.md" in
  let specs =
    [ "synthetic/invariant-basics.qnt";
      "real/quint-audit/spec/rundisc.qnt";
      "third-party/quint/two_phase_commit_modules.qnt" ]
  in
  let trim_cut s = H.trim_chars s " `" in
  let recorded_digest text path =
    let found = ref ("", "") in
    List.iter
      (fun line ->
        if fst !found = "" && H.find_opt ("| " ^ path ^ " |") line <> None
        then begin
          let cells =
            H.split "|" line |> List.map trim_cut
            |> List.filter (fun c -> c <> "")
          in
          match cells with
          | [] -> ()
          | first :: _ ->
              let last = List.nth cells (List.length cells - 1) in
              found := (H.trim first, H.trim last)
        end)
      (H.split "\n" text);
    !found
  in
  let ok = ref true in
  Printf.printf "CORPUS provenance=%s\n" provenance;
  List.iter
    (fun s ->
      let file = root ^ "/" ^ s in
      let rpath, rsha = recorded_digest (H.read_file provenance) s in
      if rpath = "" then begin
        Printf.printf "FAIL no provenance row for %s\n" s;
        ok := false
      end
      else begin
        let msha = digest_of file in
        if msha = rsha then Printf.printf "ok   %s %s\n" s msha
        else begin
          Printf.printf "FAIL %s recorded=%s measured=%s\n" s rsha msha;
          ok := false
        end
      end)
    specs;
  print_string (if !ok then "RESULT: pass\n" else "RESULT: fail\n");
  print_string "END-MARKER-CORPUS\n";
  if !ok then 0 else 1
