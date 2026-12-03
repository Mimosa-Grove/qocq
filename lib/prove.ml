(* Qocq shape routing: the fixed attempt sequence of section 6.1.
   Licence: AGPL-3.0-or-later.
   Why: each shape step is a kernel fact, so every attempt is compiled by
   `rocq compile` before it is selected. See section 6.1. *)

type shape = A | B | Refutation | Obligation | Observation

type attempt = {
  shape : shape;
  block : string;         (* the proof block for the proved file *)
  statement : string;     (* the pinned statement text, normalised later *)
  obligation_block : string; (* the Abort block, when the shape is Obligation *)
}

(* The prover is an input the run cannot decide: its absence or its slowness
   is a run error, never a failed proof (section 2.3, 6.1). *)
exception Toolchain_error of string

let rocq_binary () =
  match Sys.getenv_opt "QOCQ_ROCQ" with Some b -> b | None -> "rocq"

let read_text path =
  try
    let ic = open_in_bin path in
    let s = really_input_string ic (in_channel_length ic) in
    close_in_noerr ic;
    s
  with Sys_error _ -> ""

(* A compile that cannot load a required library never reached the kernel, so
   it decided nothing. The class is a toolchain failure: the run cannot prove
   what it cannot compile against, and the artefact's absence must not become a
   silent obligation (section 2.3, 6.1). *)
let toolchain_markers =
  [ "Unable to locate library"; "Cannot find library"; "Cannot find file" ]

let substring haystack needle =
  let nh = String.length haystack and nn = String.length needle in
  let rec at i j =
    if j = nn then true
    else if i + j >= nh then false
    else if haystack.[i + j] = needle.[j] then at i (j + 1)
    else false
  in
  let rec go i = if i + nn > nh then false else if at i 0 then true else go (i + 1) in
  nn > 0 && nh >= nn && go 0

let toolchain_failure detail =
  List.find_opt (fun marker -> substring detail marker) toolchain_markers

(* Compile [text] in a fresh temporary directory. True when rc is 0; a spawn
   failure and a timeout raise [Toolchain_error]. *)
let compiles text =
  let dir = Filename.temp_file "qocq-attempt-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let path = Filename.concat dir "Attempt.v" in
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc;
  let err_path = Filename.concat dir "err.log" in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
  let err_fd = Unix.openfile err_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600 in
  let binary = rocq_binary () in
  let argv = [| binary; "compile"; "-Q"; "lib"; ""; path |] in
  let cleanup () =
    (try Sys.remove path with Sys_error _ -> ());
    (try Sys.remove err_path with Sys_error _ -> ());
    (try Sys.remove (Filename.concat dir "Attempt.vo") with Sys_error _ -> ());
    (try Sys.remove (Filename.concat dir "Attempt.glob") with Sys_error _ -> ());
    (try Sys.remove (Filename.concat dir ".Attempt.aux") with Sys_error _ -> ());
    (try Unix.rmdir dir with Unix.Unix_error _ -> ())
  in
  let ok =
    match Unix.create_process argv.(0) argv devnull devnull err_fd with
    | exception Unix.Unix_error (e, _, _) ->
        Unix.close devnull;
        Unix.close err_fd;
        cleanup ();
        raise (Toolchain_error (Printf.sprintf "%s: %s" binary (Unix.error_message e)))
    | pid -> (
        let deadline = Unix.gettimeofday () +. 120. in
        let rec wait () =
          match Unix.waitpid [ Unix.WNOHANG ] pid with
          | 0, _ ->
              if Unix.gettimeofday () > deadline then begin
                (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
                ignore (Unix.waitpid [] pid);
                `Timeout
              end
              else begin
                Unix.sleepf 0.02;
                wait ()
              end
          | _, Unix.WEXITED 0 -> `Closed
          | _ -> `Failed
        in
        wait ())
  in
  Unix.close devnull;
  Unix.close err_fd;
  (match ok with
  | `Closed -> ()
  | `Failed -> (
      let detail = read_text err_path in
      if Sys.getenv_opt "QOCQ_DEBUG" <> None then
        Printf.eprintf "ATTEMPT FAIL:\n%s\nSTDERR:\n%s\n" text detail;
      match toolchain_failure detail with
      | Some marker ->
          cleanup ();
          raise
            (Toolchain_error
               (Printf.sprintf "%s: required library not on the load path (%s)" binary
                  marker))
      | None -> ())
  | `Timeout ->
      cleanup ();
      raise
        (Toolchain_error
           (Printf.sprintf "%s: compile timed out after 120 s" binary)));
  cleanup ();
  ok = `Closed

let first_some xs = List.find_opt (fun x -> x <> None) xs |> Option.join

let try_blocks prelude blocks =
  first_some (List.map (fun block -> if compiles (prelude ^ block) then Some block else None) blocks)

let const_list ctx =
  String.concat ", "
    (List.map (fun (n, _, _) -> Emit.uident ctx n) ctx.Emit.consts
    @ List.map (fun (n, _, _, _) -> Emit.uident ctx n) ctx.Emit.funcs)

let field_list ctx =
  String.concat " " (List.map (fun (n, _) -> Emit.vident ctx n) ctx.Emit.vars)

let action_list ctx =
  String.concat " "
    (List.map (fun (d : Ir.declaration) -> Emit.uident ctx d.Ir.name) ctx.Emit.step_actions)

(* The semantics module's definitions are opaque to `simpl` until they are
   named, so every attempt that reduces an expression unfolds them here. *)
let sem_list =
  "quint_mem quint_mem_b quint_eqb_Z quint_eqb_bool quint_and quint_or \
   quint_not quint_impl quint_iff"

let cbn_list ctx =
  let names =
    List.map (fun (n, _) -> Emit.vident ctx n) ctx.Emit.vars
    @ List.map (fun (d : Ir.declaration) -> Emit.uident ctx d.Ir.name) ctx.Emit.step_actions
    @ List.map (fun (n, _, _) -> Emit.uident ctx n) ctx.Emit.consts
    @ List.map (fun (n, _, _, _) -> Emit.uident ctx n) ctx.Emit.funcs
    @ [ "init_state" ]
  in
  String.concat " " (List.sort_uniq compare names)

let statement_of_block ?(keyword = "Lemma") name statement =
  Printf.sprintf "%s %s : %s." keyword name statement

(* ---- the init action's draws -------------------------------------------- *)

let init_draws ctx =
  match ctx.Emit.init with Some d -> Emit.draws_of d | None -> []

let init_args ctx =
  String.concat ""
    (List.map (fun (n, _) -> " " ^ Emit.ident n) (init_draws ctx))

let init_call ctx =
  match init_draws ctx with
  | [] -> "init_state"
  | draws ->
      Printf.sprintf "(init_state%s)"
        (String.concat "" (List.map (fun (n, _) -> " " ^ Emit.ident n) draws))

let init_binders ctx =
  String.concat ""
    (List.map
       (fun (n, set) ->
         Printf.sprintf " (%s : %s)" (Emit.ident n) (Emit.draw_element_type ctx set))
       (init_draws ctx))

(* The draws' membership premises and the init body's guard conjuncts. *)
let init_premises ctx =
  String.concat ""
    (List.map
       (fun (n, set) ->
         Printf.sprintf "In %s %s -> " (Emit.ident n) (Emit.set_term ctx set))
       (init_draws ctx))
  ^ String.concat ""
      (List.map (fun g -> Emit.prop ctx ~state:"tt" g ^ " -> ") (Emit.init_guards ctx))

(* A witness for the init state, when every draw is a literal set. *)
let init_witness ctx =
  let rec pick acc = function
    | [] -> Some (List.rev acc)
    | (_, Ir.App { opcode = Ir.Other "Set"; args = first :: _; _ }) :: rest ->
        pick (Emit.term ctx ~state:"tt" first :: acc) rest
    | _ -> None
  in
  match pick [] (init_draws ctx) with
  | None -> None
  | Some [] -> Some "init_state"
  | Some values ->
      Some
        (Printf.sprintf "(init_state %s)" (String.concat " " values))

let init_unfold ctx =
  "init_state" ^ (if const_list ctx = "" then "" else ", " ^ const_list ctx)

(* The statement quantifies over the init draws only when the init has them;
   otherwise it takes the pilot's closed form (sections 5.4, 6.1). *)
let quantified_init ctx core =
  let binders = init_binders ctx and premises = init_premises ctx in
  if binders = "" && premises = "" then core
  else Printf.sprintf "forall%s, %s%s" binders premises core

(* ---- shape A ------------------------------------------------------------ *)

let attempt_a ctx name =
  let p = Emit.uident ctx name in
  let consts = const_list ctx in
  let unfold_list = if consts = "" then p else p ^ ", " ^ consts in
  let stmt = Printf.sprintf "forall s : State, %s s" p in
  let proofs =
    [ Printf.sprintf "  intro s. unfold %s. cbn [%s]. simpl. reflexivity." p sem_list;
      Printf.sprintf "  intro s. unfold %s. cbn [%s]. simpl. lia." p sem_list;
      Printf.sprintf "  intro s. unfold %s. cbn [%s]. simpl. reflexivity." unfold_list
        sem_list;
      Printf.sprintf "  intro s. unfold %s. cbn [%s]. vm_compute. reflexivity." unfold_list
        sem_list;
      Printf.sprintf "  intro s. unfold %s. cbn [%s]. vm_compute. lia." unfold_list
        sem_list;
      Printf.sprintf "  intros s. unfold %s. cbn [%s]. auto." p sem_list ]
  in
  let blocks =
    List.map
      (fun proof ->
        Printf.sprintf "Theorem %s_holds : %s.\nProof.\n%s\nQed.\n" p stmt proof)
      proofs
  in
  match try_blocks (Emit.prelude ctx) blocks with
  | None -> None
  | Some block ->
      Some
        { shape = A;
          block;
          statement = statement_of_block ~keyword:"Theorem" (p ^ "_holds") stmt;
          obligation_block = "" }

(* ---- refutation --------------------------------------------------------- *)

let counterexample_statement ctx name =
  let p = Emit.uident ctx name in
  let binders = init_binders ctx and premises = init_premises ctx in
  if binders = "" && premises = "" then Printf.sprintf "%s %s -> False" p (init_call ctx)
  else Printf.sprintf "forall%s, %s~ %s %s" binders premises p (init_call ctx)

let attempt_refutation ctx name =
  let p = Emit.uident ctx name in
  let cex_stmt = counterexample_statement ctx name in
  let cex_proofs =
    [ Printf.sprintf
        "  intros; unfold %s, %s in *; cbn [%s] in *; simpl in *; lia." p
        (init_unfold ctx) sem_list;
      Printf.sprintf
        "  intros; unfold %s, %s in *; cbn [%s] in *; simpl in *; try reflexivity; try lia."
        p (init_unfold ctx) sem_list;
      Printf.sprintf
        "  intros; unfold %s, %s in *; cbn [%s] in *; vm_compute in *; try reflexivity; try lia."
        p (init_unfold ctx) sem_list ]
  in
  let cex_blocks =
    List.map
      (fun proof ->
        Printf.sprintf "Lemma %s_counterexample : %s.\nProof.\n%s\nQed.\n" p cex_stmt proof)
      cex_proofs
  in
  let prelude = Emit.prelude ctx in
  match List.find_opt (fun cex -> compiles (prelude ^ cex)) cex_blocks with
  | None -> None
  | Some cex -> (
      let refuted_stmt = Printf.sprintf "exists s : State, ~ %s s" p in
      match init_witness ctx with
      | None -> None
      | Some witness -> (
          let refuted_proofs =
            if init_draws ctx = [] then
              [ Printf.sprintf "  exists %s. exact %s_counterexample." witness p ]
            else
              [ Printf.sprintf
                  "  exists %s. apply %s_counterexample; simpl; auto." witness p;
                Printf.sprintf
                  "  exists %s. apply %s_counterexample; simpl; try reflexivity; try lia."
                  witness p ]
          in
          let refuted_blocks =
            List.map
              (fun proof ->
                Printf.sprintf "Lemma %s_refuted : %s.\nProof.\n%s\nQed.\n" p
                  refuted_stmt proof)
              refuted_proofs
          in
          match List.find_opt (fun r -> compiles (prelude ^ cex ^ r)) refuted_blocks with
          | None -> None
          | Some refuted ->
              Some
                { shape = Refutation;
                  block = cex ^ refuted;
                  statement = statement_of_block (p ^ "_refuted") refuted_stmt;
                  obligation_block = "" }))

(* ---- shape B ------------------------------------------------------------ *)

let attempt_b ctx name =
  let p = Emit.uident ctx name in
  let init_stmt =
    quantified_init ctx (Printf.sprintf "%s %s" p (init_call ctx))
  in
  let init_blocks =
    [ Printf.sprintf
        "Lemma %s_init : %s.\nProof.\n  intros; unfold %s, %s. cbn [%s]. simpl. lia.\nQed.\n"
        p init_stmt p (init_unfold ctx) sem_list;
      Printf.sprintf
        "Lemma %s_init : %s.\nProof.\n  intros; unfold %s, %s. cbn [%s]. vm_compute. lia.\nQed.\n"
        p init_stmt p (init_unfold ctx) sem_list ]
  in
  let step_stmt = Printf.sprintf "forall s s', %s s -> Next s s' -> %s s'" p p in
  let step_block =
    let proof =
      [ "  intros s s' H N. destruct N; unfold " ^ p ^ " in *;";
        "    cbn [" ^ cbn_list ctx ^ " " ^ sem_list ^ "] in *;";
        "    try (repeat match goal with";
        "      | |- context[Z.ltb ?a ?b] =>";
        "          let E := fresh \"E\" in";
        "          destruct (Z.ltb a b) eqn:E;";
        "          [ apply Z.ltb_lt in E | apply Z.ltb_ge in E ]";
        "      end);";
        "    try lia."; "Qed."; "" ]
    in
    "Lemma " ^ p ^ "_step : " ^ step_stmt ^ ".\nProof.\n" ^ String.concat "\n" proof
  in
  let reach_stmt = Printf.sprintf "forall s, Reachable s -> %s s" p in
  let reach_block =
    let init_case =
      if init_draws ctx = [] then Printf.sprintf "  - apply %s_init.\n" p
      else Printf.sprintf "  - apply %s_init; assumption.\n" p
    in
    Printf.sprintf "Lemma %s_reachable : %s.\nProof.\n" p reach_stmt
    ^ "  intros s R. induction R as [| s s' R IH S].\n"
    ^ init_case
    ^ "  - apply " ^ p ^ "_step with (s := s); assumption.\n"
    ^ "Qed.\n"
  in
  let prelude = Emit.prelude ctx in
  let rec first_ok = function
    | [] -> None
    | b :: rest -> if compiles (prelude ^ b) then Some b else first_ok rest
  in
  match first_ok init_blocks with
  | None -> None
  | Some init_block ->
      if not (compiles (prelude ^ init_block ^ step_block)) then None
      else if compiles (prelude ^ init_block ^ step_block ^ reach_block) then
        Some
          { shape = B;
            block = init_block ^ step_block ^ reach_block;
            statement = statement_of_block (p ^ "_reachable") reach_stmt;
            obligation_block = "" }
      else None

(* ---- observation -------------------------------------------------------- *)

let action_terms ctx depth =
  let actions =
    List.map (fun (d : Ir.declaration) -> Emit.uident ctx d.Ir.name) ctx.Emit.step_actions
  in
  let rec build depth =
    if depth = 0 then [ ("init_state", 0) ]
    else
      let inner = build (depth - 1) in
      inner
      @ List.concat_map
          (fun a -> List.map (fun (t, _) -> (Printf.sprintf "(%s %s)" a t, depth)) inner)
          actions
  in
  build depth

let rec reach_proof ctx term depth =
  if depth = 0 then "constructor"
  else
    let inner =
      match String.length term with
      | 0 -> "init_state"
      | n when term.[0] = '(' ->
          let inner = String.sub term 1 (n - 2) in
          let space = String.index inner ' ' in
          String.sub inner (space + 1) (String.length inner - space - 1)
      | _ -> "init_state"
    in
    Printf.sprintf "apply Reachable_step with (s := %s); [ %s | constructor ]" inner
      (reach_proof ctx inner (depth - 1))

let attempt_observation ctx name =
  if not (List.mem name ctx.Emit.observations) then None
  else
    let p = Emit.uident ctx name in
    let stmt = Printf.sprintf "exists s : State, Reachable s /\\ %s s" p in
    let prelude = Emit.prelude ctx in
    let goal_tactics =
      [ Printf.sprintf "unfold %s%s. cbn [%s]. vm_compute. lia." p
          (if const_list ctx = "" then "" else ", " ^ const_list ctx)
          sem_list;
        Printf.sprintf "unfold %s%s. cbn [%s]. vm_compute. reflexivity." p
          (if const_list ctx = "" then "" else ", " ^ const_list ctx)
          sem_list;
        Printf.sprintf "unfold %s%s. cbn [%s]. cbn. lia." p
          (if const_list ctx = "" then "" else ", " ^ const_list ctx)
          sem_list;
        Printf.sprintf "unfold %s. cbn [%s]. assumption." p sem_list ]
    in
    let build_block term reach tactic =
      Printf.sprintf
        "Lemma %s_reachable : %s.\nProof.\n  exists %s. split.\n  - %s.\n  - %s\nQed.\n"
        p stmt term reach tactic
    in
    let blocks =
      match init_witness ctx with
      | Some witness when init_draws ctx <> [] ->
          List.concat_map
            (fun reach -> List.map (fun tactic -> build_block witness reach tactic) goal_tactics)
            [ "apply Reachable_init; simpl; auto.";
              "apply Reachable_init; simpl; try reflexivity; try lia." ]
      | _ ->
          let total_actions = List.length ctx.Emit.step_actions in
          let depth = if total_actions <= 3 then 3 else 2 in
          List.concat_map
            (fun (term, d) ->
              List.map (fun tactic -> build_block term (reach_proof ctx term d) tactic)
                goal_tactics)
            (action_terms ctx depth)
    in
    match try_blocks prelude blocks with
    | None -> None
    | Some block ->
        Some
          { shape = Observation;
            block;
            statement = statement_of_block (p ^ "_reachable") stmt;
            obligation_block = "" }

(* ---- obligation -------------------------------------------------------- *)

let obligation ctx name =
  let p = Emit.uident ctx name in
  let stmt = Printf.sprintf "forall s : State, %s s" p in
  { shape = Obligation;
    block = Printf.sprintf "Lemma %s_obligation : %s.\nAbort.\n" p stmt;
    statement = statement_of_block (p ^ "_obligation") stmt;
    obligation_block = Printf.sprintf "Lemma %s_obligation : %s.\nAbort.\n" p stmt }

(* The routing of section 6.1: observation first, then the init check, then
   shape A, then shape B, then the obligation fallback. *)
let route ctx name =
  if List.mem name ctx.Emit.observations then
    match attempt_observation ctx name with Some a -> a | None -> obligation ctx name
  else
    match attempt_refutation ctx name with
    | Some a -> a
    | None -> (
        match attempt_a ctx name with
        | Some a -> a
        | None -> (
            match attempt_b ctx name with
            | Some a -> a
            | None -> obligation ctx name))
