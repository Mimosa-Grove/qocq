(* The golden family. Licence: AGPL-3.0-or-later.
   Why: the golden fixtures' byte assertions and the emitted-file compilation
   driver, both invoking qocq and rocq through the same commands. *)

module H = Hutil

(* stdout line with the C stdio flush rule the originals inherit: a flush per
   line on a terminal, none while redirected to a file or a pipe. *)
let tty = try Unix.isatty Unix.stdout with _ -> false

let line fmt =
  Printf.ksprintf
    (fun s ->
      print_string s;
      if tty then flush stdout)
    fmt

(* sh-quote: double quotes, with the four expanding bytes escaped. *)
let sh_quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '"' -> Buffer.add_string b "\\\""
      | '$' -> Buffer.add_string b "\\$"
      | '`' -> Buffer.add_string b "\\`"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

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

let basename p = match List.rev (H.split "/" p) with x :: _ -> x | [] -> p

(* sh, minus the buffer flush: the pilot's printed line stays queued so
   the child's inherited stdout lands before it, as it does under the original. *)
let sh_child cmd =
  let pid =
    Unix.create_process "/bin/sh"
      [| "/bin/sh"; "-c"; cmd |]
      Unix.stdin Unix.stdout Unix.stderr
  in
  let _, st = Unix.waitpid [] pid in
  match st with
  | Unix.WEXITED c -> c
  | Unix.WSIGNALED s -> 128 + s
  | Unix.WSTOPPED _ -> 0

let home_check () =
  match Sys.getenv_opt "HOME" with
  | Some _ -> ()
  | None -> failwith "HOME not set"

(* golden-check: each fixture matches its artefact kind. *)
let run_golden (args : string list) =
  let corpus =
    match args with
    | a :: _ -> a
    | [] -> (
        match Sys.getenv_opt "CORPUS_ROOT" with
        | Some p -> p
        | None -> failwith "CORPUS_ROOT is not set")
  in
  let qocq_arg =
    match args with
    | _ :: b :: _ -> b
    | _ -> "_build/default/bin/main.exe"
  in
  let qocq =
    if H.has_prefix "/" qocq_arg then qocq_arg
    else Sys.getcwd () ^ "/" ^ qocq_arg
  in
  let dir = "/tmp/qocq-golden-" ^ Hosts.unique () in
  Hosts.mkdir dir;
  let failures = ref [] in
  let fail msg = failures := msg :: !failures in
  let contract_digest =
    "b8231466d608c860f058b6a0198147a7ebf0ec0d4c532c75d9f80a6ee6c8344a"
  in
  let fixture_digest =
    Hosts.sh_capture "sha256sum test/fixtures/invariant-basics.qnt"
  in
  if not (H.contains contract_digest fixture_digest) then
    fail "test/fixtures/invariant-basics.qnt digest differs from the contract pin";
  List.iter
    (fun name ->
      if not (Hosts.exists ("test/golden/" ^ name)) then
        fail ("missing golden " ^ name))
    [ "invariant_basics.v"; "invariant_basics.pin"; "invariant_basics.report" ];
  let cases =
    [ ("real/quint-audit/spec/rundisc.qnt", "rundisc", "refuse");
      ("third-party/quint/two_phase_commit_modules.qnt",
       "two_phase_commit_modules", "refuse") ]
  in
  List.iter
    (fun (rel, stem, kind) ->
      let cmd =
        "cd " ^ sh_quote corpus ^ " && " ^ sh_quote qocq ^ " emit --out "
        ^ sh_quote dir ^ " " ^ sh_quote rel ^ " > "
        ^ sh_quote (dir ^ "/emit.log") ^ " 2>&1"
      in
      let rc = Hosts.sh cmd in
      let report_path = dir ^ "/" ^ stem ^ ".report" in
      let want_path = "test/golden/" ^ stem ^ ".report" in
      let got =
        if Hosts.exists report_path then H.read_file report_path else ""
      in
      let want = H.read_file want_path in
      if got <> want then
        fail (stem ^ ": report differs; got " ^ got ^ "want " ^ want);
      if kind = "refuse" && Hosts.exists (dir ^ "/" ^ stem ^ ".v") then
        fail (stem ^ ": a refused entry wrote a .v");
      line "GOLDEN %s kind=%s rc=%d\n" stem kind rc;
      List.iter (fun f -> Hosts.rm (dir ^ "/" ^ f)) (Hosts.dir dir))
    cases;
  Hosts.rmdir dir;
  if !failures = [] then begin
    line "GOLDEN fixtures=3 reports=2\n";
    line "END-MARKER-GOLDEN pass\n";
    0
  end
  else begin
    List.iter (fun f -> line "GOLDEN-FAIL %s\n" f) (List.rev !failures);
    line "END-MARKER-GOLDEN fail\n";
    1
  end

let pinned_suffixes =
  [ "_reachable"; "_refuted"; "_holds"; "_counterexample"; "_obligation" ]

(* compile-emitted: the emitted tree builds and every pinned statement closes. *)
let run_compile_emitted (args : string list) =
  let golden = match args with a :: _ -> a | [] -> "test/golden" in
  let rocq =
    match Sys.getenv_opt "QOCQ_ROCQ" with Some r -> r | None -> "rocq"
  in
  let q = " -Q lib \"\"" in
  let dir = "/tmp/qocq-build-" ^ Hosts.unique () in
  Hosts.mkdir dir;
  let failures = ref [] in
  let worst = ref 0 in
  let fail msg = failures := msg :: !failures in
  let compile_file src name_opt =
    let name = match name_opt with Some n -> n | None -> basename src in
    let out = dir ^ "/" ^ name in
    H.write_file out (H.read_file src);
    let rc = Hosts.sh (rocq ^ " compile" ^ q ^ " " ^ sh_quote out) in
    let vo = replace_all ".v" ".vo" out in
    let vo_ok = Hosts.exists vo in
    if rc <> 0 then fail (src ^ ": rc=" ^ string_of_int rc);
    if not vo_ok then fail (src ^ ": no .vo");
    if rc > !worst then worst := rc;
    line "rocq compile rc=%d vo=%s file=%s\n" rc
      (if vo_ok then "present" else "absent")
      src;
    out
  in
  let sem_rc = Hosts.sh (rocq ^ " compile -Q lib \"\" lib/quint_semantics.v") in
  if sem_rc <> 0 then fail ("quint_semantics.v: rc=" ^ string_of_int sem_rc);
  line "rocq compile rc=%d semantics=lib/quint_semantics.v\n" sem_rc;
  let proved = compile_file (golden ^ "/invariant_basics.v") None in
  let n = ref 0 in
  List.iter
    (fun f ->
      let src = "test/strengthened/" ^ f in
      if H.has_suffix ".obligations.v" f then begin
        incr n;
        ignore
          (compile_file src (Some ("Obligations" ^ string_of_int !n ^ ".v")))
      end
      else if H.has_suffix ".v" f then ignore (compile_file src None))
    (Hosts.dir "test/strengthened");
  let text = H.read_file proved in
  List.iter
    (fun d ->
      List.iter
        (fun f ->
          if H.has_suffix ".v" f then begin
            let body = H.read_file (d ^ "/" ^ f) in
            if H.contains "Admitted" body then
              fail (d ^ "/" ^ f ^ ": Admitted token");
            if H.contains "Axiom" body then fail (d ^ "/" ^ f ^ ": Axiom token")
          end)
        (Hosts.dir d))
    [ "test/golden"; "test/strengthened" ];
  let names = ref [] in
  List.iter
    (fun line_text ->
      let t = H.trim line_text in
      if H.has_prefix "Lemma " t || H.has_prefix "Theorem " t then begin
        let name =
          match H.split " " t with _ :: name :: _ -> name | _ -> ""
        in
        if List.exists (fun s -> H.has_suffix s name) pinned_suffixes then
          names := name :: !names
      end)
    (H.split "\n" text);
  let names = List.rev !names in
  if names = [] then fail "no pinned statements found";
  let assumption_file = dir ^ "/Assumptions.v" in
  let scratch = Buffer.create (String.length text + 64) in
  Buffer.add_string scratch text;
  List.iter
    (fun name ->
      Buffer.add_string scratch ("\nPrint Assumptions " ^ name ^ "."))
    names;
  H.write_file assumption_file (Buffer.contents scratch);
  let a_log = dir ^ "/assumptions.log" in
  let a_rc =
    Hosts.sh
      (rocq ^ " compile" ^ q ^ " " ^ sh_quote assumption_file ^ " > "
      ^ sh_quote a_log ^ " 2>&1")
  in
  let a_out = if Hosts.exists a_log then H.read_file a_log else "" in
  let closed =
    List.length
      (List.filter
         (fun l -> l = "Closed under the global context")
         (H.split "\n" a_out))
  in
  if a_rc <> 0 then fail ("assumptions compile rc=" ^ string_of_int a_rc);
  if closed <> List.length names then
    fail
      ("Closed under the global context " ^ string_of_int closed ^ "/"
      ^ string_of_int (List.length names));
  List.iter (fun f -> Hosts.rm (dir ^ "/" ^ f)) (Hosts.dir dir);
  Hosts.rmdir dir;
  if !failures = [] then begin
    line "ROCQ-BUILD worst_rc=%d\n" !worst;
    line "END-MARKER-QOCQ-BUILD worst_rc=0\n";
    line "ASSUMPTIONS closed=%d statements=%d\n" closed (List.length names);
    line "END-MARKER-ASSUMPTIONS\n";
    0
  end
  else begin
    List.iter (fun f -> line "BUILD-FAIL %s\n" f) (List.rev !failures);
    line "END-MARKER-QOCQ-BUILD fail\n";
    line "END-MARKER-ASSUMPTIONS fail\n";
    1
  end

(* compile-pilot: compile one pilot .v from a temporary directory. *)
let run_compile_pilot (args : string list) =
  home_check ();
  let pilot_dir =
    match args with
    | a :: _ -> a
    | [] -> (
        match Sys.getenv_opt "PILOT_DIR" with
        | Some p -> p
        | None -> failwith "PILOT_DIR is not set")
  in
  let fresh_dir base =
    ignore (Hosts.sh ("rm -rf " ^ sh_quote base));
    ignore (Hosts.sh ("mkdir -p " ^ sh_quote base));
    base
  in
  let work = fresh_dir ("/tmp/qocq-pilot-" ^ Hosts.unique ()) in
  let source = pilot_dir ^ "/invariant_basics.v" in
  let target = work ^ "/invariant_basics.v" in
  H.write_file target (H.read_file source);
  let cmd =
    "eval $(opam env --switch=qocq --set-switch) && cd " ^ sh_quote work
    ^ " && rocq compile invariant_basics.v"
  in
  line "PILOT source=%s work=%s\n" source work;
  let rc = sh_child cmd in
  let vo_exists = Hosts.exists (work ^ "/invariant_basics.vo") in
  line "rocq compile rc=%d vo=%s\n" rc (if vo_exists then "present" else "missing");
  let ok = rc = 0 && vo_exists in
  line "%s" (if ok then "RESULT: pass\n" else "RESULT: fail\n");
  line "END-MARKER-ROCQ-PILOT\n";
  if ok then 0 else 1
