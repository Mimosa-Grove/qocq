(* Qocq emission: the shallow embedding of section 5.
   Licence: AGPL-3.0-or-later.
   Why: one deterministic translator from the admitted subset to Rocq source.
   See sections 5.1 to 6.6. *)

open Quint_types

type ctx = {
  path : string;
  types : (string * ty) list;
  vars : (string * ty) list;
  params : (string * ty) list;  (* the enclosing pure definition's parameters *)
  consts : (string * ty * Ir.expr) list;
  funcs : (string * ty * (string * ty) list * Ir.expr) list;
  str_values : (string * string) list;  (* literal -> constructor *)
  decls : Ir.declaration list;
  init : Ir.declaration option;
  step_actions : Ir.declaration list;
  properties : (string * Ir.expr) list;  (* selected, source order *)
  observations : string list;
  clauses : (string * Ir.expr) list;     (* strengthening clauses, resolved *)
  canon : (string * string) list;        (* declared type name -> canonical name *)
  (* A user identifier whose rendered form equals a name the emitter generates
     for this entry takes the escape suffix, per entry and per role, so no
     other entry moves. *)
  esc_types : (string * string) list;
  esc_ctors : (string * string) list;
  esc_decls : (string * string) list;
  esc_vars : (string * string) list;
  esc_clauses : (string * string) list;
  (* (record, field) -> the projection name this entry allocates. *)
  proj : ((string * string) * string) list;
}

(* A term position whose type does not resolve would emit a placeholder. The
   emitter stops instead, and classification refuses the entry first. *)
exception Unresolved of string

(* The declared body a type name denotes, with the name kept when the file
   does not declare it. The resolution is the shared grammar fact. *)
let resolve_body (types : (string * ty) list) (t : ty) = Grammar.resolve_body types t

(* Quint's type identity is structural: two declarations with the same body
   are one type to the producer, while a Gallina Record or Inductive is
   nominal. One structural body therefore emits one declaration, named by the
   first declaration in source order, and every other declaration name
   resolves to it. A set or str body emits a transparent Definition,
   so those declarations keep one name each. *)
let rec type_key t =
  match t with
  | TInt -> "int"
  | TBool -> "bool"
  | TStr -> "str"
  | TConst name -> "const:" ^ name
  | TSet e -> "set(" ^ type_key e ^ ")"
  | TList e -> "list(" ^ type_key e ^ ")"
  | TFun (a, b) -> "fun(" ^ type_key a ^ "," ^ type_key b ^ ")"
  | TOper (args, res) ->
      "oper(" ^ String.concat "," (List.map type_key args) ^ ":" ^ type_key res ^ ")"
  | TRecord fields ->
      "rec{"
      ^ String.concat ";" (List.sort compare (List.map (fun (f, t) -> f ^ ":" ^ type_key t) fields))
      ^ "}"
  | TSum constructors ->
      "sum{" ^ String.concat ";" (List.sort compare (List.map fst constructors)) ^ "}"
  | TEmpty -> "empty"
  | TUnknown s -> "unknown:" ^ s

let canonical_names types =
  let seen = Hashtbl.create 16 in
  List.fold_left
    (fun acc (name, body) ->
      match body with
      | TRecord _ | TSum _ -> (
          let key = type_key body in
          match Hashtbl.find_opt seen key with
          | Some first -> acc @ [ (name, first) ]
          | None ->
              Hashtbl.add seen key name;
              acc @ [ (name, name) ])
      | _ -> acc)
    [] types

let canon_name ctx name =
  match List.assoc_opt name ctx.canon with Some n -> n | None -> name

(* A Gallina identifier must not be a keyword, and it must not shadow a name
   the emitted machine and its proof scripts bind (section 2.1, AC-1). The
   escape is a fixed suffix, so it is deterministic.

   The fixed set is derived from the emitted text, never inherited: every
   identifier the emitted text uses unqualified that the emitted file's imports
   resolve as a global name takes the escape. The set is re-derived from the
   emitted text, so an emitted-text change re-derives it. *)
let reserved_words =
  [ "as"; "at"; "cofix"; "else"; "end"; "exists"; "fix"; "for"; "forall";
    "fun"; "if"; "in"; "let"; "match"; "mod"; "return"; "Set"; "then";
    "Type"; "using"; "where"; "with"; "Prop"; "SProp"; "Definition";
    "Inductive"; "Record"; "Lemma"; "Theorem"; "Proof"; "Qed"; "Abort";
    "Admitted"; "admit"; "Axiom"; "Require"; "Import"; "Export"; "Section";
    "Module"; "Variable"; "Hypothesis"; "Notation"; "Ltac"; "Open"; "Scope";
    "Local"; "Global"; "Arguments"; "Print"; "Check"; "Compute"; "Example";
    "Fixpoint"; "Structure"; "Class"; "Instance"; "Context"; "Universe";
    "Parameter"; "Conjecture"; "Remark"; "Corollary"; "Fact"; "Program";
    "Obligation"; "Solve"; "Defined"; "Transparent"; "Opaque"; "Hint";
    "Resolve"; "Rewrite"; "Implicit"; "Explicit"; "Infix"; "Declare"; "Add";
    "Remove"; "Restart"; "Undo"; "Back"; "exact"; "reflexivity"; "simpl";
    "cbn"; "unfold"; "apply"; "intros"; "intro"; "destruct"; "induction";
    "auto"; "lia"; "constructor"; "split"; "assumption"; "exists";
    (* imported Gallina names the emitted text uses unqualified: the scalar
       type, the set and map vocabulary, the propositions, the bools and the
       proof-script tactic name (derived from the emitted text). *)
    "Z"; "bool"; "true"; "false"; "list"; "nil"; "In"; "True"; "False";
    "repeat";
    (* emitter-fixed names: the state parameter, the machine, the proof locals *)
    "s"; "s'"; "H"; "N"; "E"; "R"; "S"; "IH"; "State"; "Next"; "Reachable";
    "init_state"; "mkState"; "StrLit"; "StrLit_eqb"; "quint_mem";
    "quint_mem_b"; "quint_eqb_Z"; "quint_eqb_bool"; "quint_and"; "quint_or";
    "quint_not"; "quint_impl"; "quint_iff"; "quint_in_range" ]

(* The character-level stem rule of section D-21, shared by file stems and
   identifiers. *)
let sanitise name =
  let buf = Buffer.create (String.length name) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> Buffer.add_char buf c
      | _ -> Buffer.add_char buf '_')
    name;
  let s = Buffer.contents buf in
  if s = "" then "x"
  else if s.[0] >= '0' && s.[0] <= '9' then "q_" ^ s
  else s

let ident name =
  let s = sanitise name in
  if List.mem s reserved_words then s ^ "_q" else s

(* One renderer per identifier role. A role map carries the user names this
   entry escaped; every other name keeps the bytes it always had. *)
let role_name role name = match List.assoc_opt name role with Some s -> s | None -> ident name

let ty_name ctx name = role_name ctx.esc_types name
let ctor_name ctx name = role_name ctx.esc_ctors name
let uident ctx name = role_name ctx.esc_decls name
let vident ctx name = role_name ctx.esc_vars name

(* A strengthening clause's emitted definition carries the st_ prefix, so its
   role's rendering is the suffix the closure settles. *)
let clause_name ctx name = "st_" ^ role_name ctx.esc_clauses name

let stem_of_path path = sanitise (Filename.remove_extension (Filename.basename path))

(* ---- string literals ---------------------------------------------------- *)

(* The literal walk is shared with classification (Strlits): a field label is a
   string node and never a value, so both components read one derivation. *)

let add_unique acc x = if List.mem x acc then acc else acc @ [ x ]

(* The StrLit enumeration keys by literal value only: equal literals share
   one constructor, and a constant's name never becomes a constructor of its
   own (section 5.2 case 7). *)
let str_value_constructors decls =
  let literals =
    List.concat_map
      (fun (d : Ir.declaration) ->
        match d.Ir.body with None -> [] | Some b -> Strlits.literals_in b)
      decls
  in
  let used = Hashtbl.create 8 in
  List.fold_left add_unique [] literals
  |> List.map (fun v ->
         let base = "str_" ^ sanitise v in
         let rec pick i =
           let candidate = if i = 0 then base else base ^ string_of_int i in
           if Hashtbl.mem used candidate then pick (i + 1)
           else begin
             Hashtbl.add used candidate ();
             candidate
           end
         in
         (v, pick 0))

let constructor_of ctx value =
  match List.assoc_opt value ctx.str_values with
  | Some c -> c
  | None -> "str_" ^ sanitise value

(* ---- type naming -------------------------------------------------------- *)

(* An anonymous record or variant type takes a generated name derived from the
   place that declares it, so one input always derives one name. A name a
   declaration already took yields to a numeric suffix, so a declared type and
   a derived one never share a constant (the anonymous-type case). *)
let generate_name kind owner path taken =
  let tail = if path = "" then sanitise owner else sanitise (owner ^ "_" ^ path) in
  let base = kind ^ "_" ^ tail in
  let rec pick i =
    let candidate = if i = 0 then base else base ^ string_of_int i in
    if List.mem_assoc candidate taken then pick (i + 1) else candidate
  in
  pick 0

let rec expand_type types kind owner path t =
  match t with
  | TRecord fields | TSum fields ->
      let name = generate_name kind owner path types in
      let expanded, inner =
        List.fold_left
          (fun (acc_fields, acc_types) (fname, fty) ->
            let t', added =
              expand_type acc_types kind owner (path ^ "_" ^ fname) fty
            in
            ((fname, t') :: acc_fields, added))
          ([], []) fields
      in
      let added = types @ inner in
      let fields' = List.rev expanded in
      let declared = match t with TRecord _ -> TRecord fields' | _ -> TSum fields' in
      (TConst name, added @ [ (name, declared) ])
  | TSet e ->
      let e', added = expand_type types kind owner path e in
      (TSet e', added)
  | TList e ->
      let e', added = expand_type types kind owner path e in
      (TList e', added)
  | TFun (a, b) ->
      let a', added_a = expand_type types kind owner path a in
      let b', added_b = expand_type added_a kind owner path b in
      (TFun (a', b'), added_b)
  | t -> (t, types)

let expand_named_type types kind owner (t : ty) =
  expand_type types kind owner "" t

(* ---- types -------------------------------------------------------------- *)

let rec gallina_type ctx t =
  match t with
  | TInt -> "Z"
  | TBool -> "bool"
  | TStr -> "StrLit"
  | TConst name -> "T_" ^ ty_name ctx (canon_name ctx name)
  | TSet e -> "(list " ^ gallina_type ctx e ^ ")"
  | TList e -> "(list " ^ gallina_type ctx e ^ ")"
  | TFun (a, b) -> "(" ^ gallina_type ctx a ^ " -> " ^ gallina_type ctx b ^ ")"
  | TSum _ -> "unit"
  | TRecord _ -> "unit"
  | TOper _ | TEmpty | TUnknown _ -> "unit"

let field_name ctx name = vident ctx name

(* A projection's name is derived from its record and field, so two records can
   derive one spelling; the allocation in make_ctx gives the later one a
   numeric suffix and this lookup carries it. *)
let projection ctx type_name field =
  match List.assoc_opt (type_name, field) ctx.proj with
  | Some n -> n
  | None -> "f_" ^ ty_name ctx type_name ^ "_" ^ ident field

let record_fields ctx t =
  match resolve_body ctx.types t with
  | TRecord fields -> Some fields
  | _ -> None

let record_name ctx t =
  match t with
  | TConst name -> (
      match resolve_body ctx.types t with TRecord _ -> Some (canon_name ctx name) | _ -> None)
  | _ -> None

let emit_types ctx buf =
  List.iter
    (fun (name, t) ->
      match t with
      | TSum constructors ->
          if canon_name ctx name <> name then ()
          else begin
          Buffer.add_string buf
            (Printf.sprintf "Inductive T_%s : Type :=\n" (ty_name ctx name));
          List.iteri
            (fun i (cname, _carrier) ->
              Buffer.add_string buf
                (Printf.sprintf "| %s%s\n" (ctor_name ctx cname)
                   (if i = List.length constructors - 1 then "." else "")))
            constructors;
          Buffer.add_char buf '\n';
          Buffer.add_string buf
            (Printf.sprintf
               "Definition T_%s_eqb (a b : T_%s) : bool :=\n  match a, b with\n"
               (ty_name ctx name) (ty_name ctx name));
          List.iter
            (fun (cname, _) ->
              Buffer.add_string buf
                (Printf.sprintf "  | %s, %s => true\n" (ctor_name ctx cname)
                   (ctor_name ctx cname)))
            constructors;
          if List.length constructors > 1 then
            Buffer.add_string buf "  | _, _ => false\n";
          Buffer.add_string buf "  end.\n\n"
          end
      | TRecord fields ->
          if canon_name ctx name <> name then ()
          else begin
          Buffer.add_string buf
            (Printf.sprintf "Record T_%s : Type := mk_%s {\n" (ty_name ctx name)
               (ty_name ctx name));
          List.iteri
            (fun i (fname, fty) ->
              Buffer.add_string buf
                (Printf.sprintf "  %s : %s%s\n" (projection ctx name fname)
                   (gallina_type ctx fty)
                   (if i = List.length fields - 1 then "" else ";")))
            fields;
          Buffer.add_string buf "}.\n\n"
          end
      | TStr ->
          Buffer.add_string buf
            (Printf.sprintf "Definition T_%s := StrLit.\n\n" (ty_name ctx name))
      | TSet e ->
          Buffer.add_string buf
            (Printf.sprintf "Definition T_%s := (list %s).\n\n" (ty_name ctx name)
               (gallina_type ctx e))
      | _ -> ())
    ctx.types

let emit_strlit ctx buf =
  if ctx.str_values <> [] then begin
    Buffer.add_string buf "Inductive StrLit : Type :=\n";
    List.iteri
      (fun i (_, c) ->
        Buffer.add_string buf
          (Printf.sprintf "| %s%s\n" c
             (if i = List.length ctx.str_values - 1 then "." else "")))
      ctx.str_values;
    Buffer.add_string buf
      "\nDefinition StrLit_eqb (a b : StrLit) : bool :=\n  match a, b with\n";
    List.iter
      (fun (_, c) -> Buffer.add_string buf (Printf.sprintf "  | %s, %s => true\n" c c))
      ctx.str_values;
    if List.length ctx.str_values > 1 then
      Buffer.add_string buf "  | _, _ => false\n";
    Buffer.add_string buf "  end.\n\n"
  end

(* ---- expression translation -------------------------------------------- *)

let var_type ctx name =
  match List.assoc_opt name ctx.vars with
  | Some t -> Some t
  | None -> (
      match List.assoc_opt name ctx.params with
      | Some t -> Some t
      | None -> (
          match List.find_opt (fun (n, _, _) -> n = name) ctx.consts with
          | Some (_, t, _) -> Some t
          | None -> (
              match List.find_opt (fun (n, _, _, _) -> n = name) ctx.funcs with
              | Some (_, res, _, _) -> Some res
              | None -> None)))

let name_is_state ctx name = List.mem_assoc name ctx.vars

let rec type_of ctx (e : Ir.expr) : ty option =
  match e with
  | Ir.Int _ -> Some TInt
  | Ir.Bool _ -> Some TBool
  | Ir.Str _ -> Some TStr
  | Ir.Name { name; _ } -> var_type ctx name
  | Ir.Let { body; _ } -> type_of ctx body
  | Ir.App { opcode; args; _ } -> (
      match (opcode, args) with
      | Ir.Other "field", [ x; Ir.Str { value; _ } ] -> (
          match type_of ctx x with
          | Some t -> (
              match record_fields ctx t with
              | Some fields -> List.assoc_opt value fields
              | None -> None)
          | None -> None)
      | Ir.Other "get", m :: _ -> (
          match type_of ctx m with Some (TFun (_, v)) -> Some v | _ -> None)
      | Ir.Other "set", m :: _ -> type_of ctx m
      | Ir.Other "Rec", _ -> None
      | Ir.Other op, _
        when List.mem (Grammar.canonical op) Grammar.int_ops ->
          Some TInt
      | Ir.Other "ite", [ _; a; _ ] -> type_of ctx a
      | Ir.Other ("Set" | "TSet"), first :: _ ->
          Option.map (fun t -> TSet t) (type_of ctx first)
      | (Ir.Eq | Ir.Neq | Ir.And | Ir.Or | Ir.Not | Ir.Implies | Ir.Iff), _ -> Some TBool
      | Ir.Other op, _
        when List.mem (Grammar.canonical op) Grammar.bool_ops -> Some TBool
      | Ir.Other name, _ -> (
          match List.find_opt (fun (n, _, _, _) -> n = name) ctx.funcs with
          | Some (_, res, _, _) -> Some res
          | None -> None)
      | _ -> None)
  | Ir.Lambda _ | Ir.Unknown _ -> None

let eqb_for ctx t =
  match t with
  | Some TInt -> "quint_eqb_Z"
  | Some TBool -> "quint_eqb_bool"
  | Some TStr -> "StrLit_eqb"
  | Some (TConst name) -> (
      match resolve_body ctx.types (TConst name) with
      | TSum _ -> "T_" ^ ty_name ctx (canon_name ctx name) ^ "_eqb"
      | _ -> "quint_eqb_Z")
  | _ -> "quint_eqb_Z"

let elem_eqb ctx e = eqb_for ctx (type_of ctx e)

let rec type_code ctx t =
  match t with
  | TInt -> "Z"
  | TBool -> "bool"
  | TStr -> "StrLit"
  | TConst name -> ty_name ctx (canon_name ctx name)
  | TSet e -> "set_" ^ type_code ctx e
  | TList e -> "list_" ^ type_code ctx e
  | TFun (a, b) -> "map_" ^ type_code ctx a ^ "_" ^ type_code ctx b
  | _ -> "t"

(* The per-map-type tag the read helper, the update helper and the domain
   guard are named after. *)
let map_tag ctx e =
  match type_of ctx e with
  | Some (TFun (a, b)) -> type_code ctx a ^ "_" ^ type_code ctx b
  | _ -> "x"

let read_helper ctx e = "read_map_" ^ map_tag ctx e

(* The fields of a record literal, in source order. *)
let literal_fields args =
  let rec go acc = function
    | Ir.Str { value; _ } :: v :: rest -> go ((value, v) :: acc) rest
    | _ -> List.rev acc
  in
  go [] args

(* A record literal with no expected type resolves by its field set against a
   declared record body. The match is order-insensitive and must single out
   one canonical record; two declarations that stay distinct but share the
   field names leave the literal unresolved. *)
let match_by_field_set ctx names =
  let want = List.sort compare names in
  let hits =
    List.filter_map
      (fun (n, body) ->
        match body with
        | TRecord fs when List.sort compare (List.map fst fs) = want ->
            Some (canon_name ctx n, body)
        | _ -> None)
      ctx.types
  in
  match hits with
  | (n, body) :: rest when List.for_all (fun (m, _) -> m = n) rest -> Some (n, body)
  | _ -> None

(* A set literal's element type: the first element's when it has one, and the
   declared element type of an empty literal. The declared type is resolved
   through the shared grammar fact, so a declared set type's element name
   reaches the literal. *)
let set_elem_type ctx expect args =
  match args with
  | first :: _ -> type_of ctx first
  | [] -> (
      match expect with
      | Some t -> (match resolve_body ctx.types t with TSet e -> Some e | _ -> None)
      | None -> None)

(* The element type of a nondet draw's operand, resolved through the declared
   body of a set type. *)
let draw_elem_type ctx set =
  match set with
  | Ir.App { opcode = Ir.Other "Set"; args = first :: _; _ } -> type_of ctx first
  | Ir.Name { name; _ } -> (
      match var_type ctx name with
      | Some t -> (match resolve_body ctx.types t with TSet e -> Some e | _ -> None)
      | None -> None)
  | _ -> None

let same_type ctx a b = resolve_body ctx.types a = resolve_body ctx.types b

(* The construction-site type check: every term position whose type the
   emitter reads from context. A position with no resolvable type would emit a
   placeholder, and a record shape that does not match its declared type emits
   a file that does not compile, so both are reported and classification
   refuses the entry. *)
let rec check_term ctx ?expect (e : Ir.expr) : string list =
  match e with
  | Ir.Int _ | Ir.Bool _ | Ir.Str _ | Ir.Name _ -> []
  | Ir.Let { binder; binder_body; body; _ } ->
      let draw =
        match binder_body with
        | Ir.App { opcode = Ir.Other "oneOf"; args = [ set ]; _ } ->
            if draw_elem_type ctx set = None then
              [ "nondet draw " ^ binder ^ " has no resolvable element type" ]
            else []
        | other -> check_term ctx other
      in
      draw @ check_term ctx body
  | Ir.Lambda { body; _ } -> check_term ctx body
  | Ir.Unknown _ -> []
  | Ir.App { opcode; args; _ } as app -> (
      match Grammar.assign_pair app with
      | Some (name, rhs) -> (
          match List.assoc_opt name ctx.vars with
          | Some t -> check_term ctx ~expect:t rhs
          | None -> check_term ctx rhs)
      | None -> (
          match (opcode, args) with
      | Ir.Other "ite", [ c; a; b ] ->
          check_term ctx c @ check_term ctx ?expect a @ check_term ctx ?expect b
      | Ir.Other "with", [ r; Ir.Str { value = field; _ }; v ] -> (
          let rty =
            match type_of ctx r with Some t -> Some t | None -> expect
          in
          match rty with
          | Some t -> (
              match (record_name ctx t, record_fields ctx t) with
              | Some _, Some fs ->
                  let vexpect = List.assoc_opt field fs in
                  let field_ok =
                    if vexpect = None then
                      [ "with field " ^ field ^ " is not in the record" ]
                    else []
                  in
                  field_ok @ check_term ctx ~expect:t r @ check_term ctx ?expect:vexpect v
              | _ -> [ "with operand has no record type (" ^ field ^ ")" ])
          | None -> [ "with operand has no record type (" ^ field ^ ")" ])
      | Ir.Other "Rec", args -> (
          let fields = literal_fields args in
          let names = List.map fst fields in
          let resolved =
            match expect with
            | Some t -> (
                match record_fields ctx t with
                | Some fs when List.sort compare (List.map fst fs) = List.sort compare names
                  -> Ok t
                | Some _ ->
                    Error [ "record literal field set does not match its declared record" ]
                | None -> Error [ "record literal has no resolved record type" ])
            | None -> (
                match match_by_field_set ctx names with
                | Some (_, t) -> Ok t
                | None -> Error [ "record literal has no resolved record type" ])
          in
          match resolved with
          | Error problems -> problems
          | Ok t -> (
              match record_fields ctx t with
              | None -> [ "record literal has no resolved record type" ]
              | Some fs ->
                  List.concat_map
                    (fun (f, v) ->
                      match List.assoc_opt f fs with
                      | None -> [ "record literal field " ^ f ^ " is not in the record" ]
                      | Some fty ->
                          let mismatch =
                            match type_of ctx v with
                            | Some vt when not (same_type ctx vt fty) ->
                                [ "record literal field " ^ f ^ " value does not match its type" ]
                            | _ -> []
                          in
                          mismatch @ check_term ctx ~expect:fty v)
                    fields))
      | Ir.Other "field", [ x; Ir.Str { value = field; _ } ] -> (
          match type_of ctx x with
          | Some t -> (
              match record_fields ctx t with
              | Some fs ->
                  let field_ok =
                    if List.mem_assoc field fs then []
                    else [ "field " ^ field ^ " is not in the record" ]
                  in
                  field_ok @ check_term ctx ~expect:t x
              | None -> [ "field access on a non-record type (" ^ field ^ ")" ])
          | None -> [ "field access has no resolvable record type (" ^ field ^ ")" ])
      | Ir.Other "Set", args -> (
          match set_elem_type ctx expect args with
          | Some elem -> List.concat_map (check_term ctx ~expect:elem) args
          | None when args = [] -> [ "set literal has no resolvable element type" ]
          | None -> List.concat_map (check_term ctx) args)
      | Ir.Other "get", [ m; k ] ->
          let key = match type_of ctx m with Some (TFun (a, _)) -> Some a | _ -> None in
          check_term ctx m @ check_term ctx ?expect:key k
      | Ir.Other "set", [ m; k; v ] ->
          let kt, vt =
            match type_of ctx m with
            | Some (TFun (a, b)) -> (Some a, Some b)
            | _ -> (None, None)
          in
          check_term ctx m @ check_term ctx ?expect:kt k @ check_term ctx ?expect:vt v
      | Ir.Other _op, args when Grammar.is_membership_op _op -> (
          match Grammar.membership_operands opcode args with
          | Some (x, s) ->
              let elem =
                match type_of ctx s with
                | Some t -> (
                    match resolve_body ctx.types t with TSet e -> Some e | _ -> None)
                | None -> None
              in
              check_term ctx ?expect:elem x @ check_term ctx s
          | None -> List.concat_map (check_term ctx) args)
      | Ir.Other name, args -> (
          match List.find_opt (fun (n, _, _, _) -> n = name) ctx.funcs with
          | Some (_, _, params, _) ->
              List.concat
                (List.mapi
                   (fun i a ->
                     let arg_expect =
                       match List.nth_opt params i with Some (_, t) -> Some t | None -> None
                     in
                     check_term ctx ?expect:arg_expect a)
                   args)
          | None -> List.concat_map (check_term ctx) args)
      | _ -> List.concat_map (check_term ctx) args))

(* Every term position of one declaration: a pure definition's body takes its
   result type, a constant's body its declared type, and an action or property
   body is read assignment by assignment. *)
let check_declaration ctx (d : Ir.declaration) : string list =
  match d.Ir.body with
  | None -> []
  | Some body ->
      let ctx', expect =
        match List.find_opt (fun (n, _, _, _) -> n = d.Ir.name) ctx.funcs with
        | Some (_, res, params, _) -> ({ ctx with params }, Some res)
        | None -> (
            match List.find_opt (fun (n, _, _) -> n = d.Ir.name) ctx.consts with
            | Some (_, t, _) -> (ctx, Some t)
            | None -> (ctx, None))
      in
      check_term ctx' ?expect body

let rec term ctx ~state ?expect (e : Ir.expr) : string =
  match e with
  | Ir.Int { value; _ } -> string_of_int value
  | Ir.Bool { value; _ } -> if value then "true" else "false"
  | Ir.Str { value; _ } -> constructor_of ctx value
  | Ir.Name { name; _ } ->
      if name_is_state ctx name then Printf.sprintf "(%s %s)" (vident ctx name) state
      else uident ctx name
  | Ir.App { opcode; args; _ } -> (
      match (opcode, args) with
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "iadd" ->
          Printf.sprintf "(%s + %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "isub" ->
          Printf.sprintf "(%s - %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "imul" ->
          Printf.sprintf "(%s * %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a ] when Grammar.canonical op = "iuminus" ->
          Printf.sprintf "(Z.opp %s)" (term ctx ~state a)
      | Ir.Not, [ a ] -> Printf.sprintf "(quint_not %s)" (bool_expr ctx ~state a)
      | Ir.And, args -> and_bools (List.map (bool_expr ctx ~state) args)
      | Ir.Or, args -> or_bools (List.map (bool_expr ctx ~state) args)
      | Ir.Implies, [ a; b ] ->
          Printf.sprintf "(quint_impl %s %s)" (bool_expr ctx ~state a)
            (bool_expr ctx ~state b)
      | Ir.Iff, [ a; b ] ->
          Printf.sprintf "(quint_iff %s %s)" (bool_expr ctx ~state a)
            (bool_expr ctx ~state b)
      | Ir.Eq, [ a; b ] -> eq_bool ctx ~state a b
      | Ir.Neq, [ a; b ] -> Printf.sprintf "(quint_not %s)" (eq_bool ctx ~state a b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "ilt" ->
          Printf.sprintf "(Z.ltb %s %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "ilte" ->
          Printf.sprintf "(Z.leb %s %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "igt" ->
          Printf.sprintf "(Z.ltb %s %s)" (term ctx ~state b) (term ctx ~state a)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "igte" ->
          Printf.sprintf "(Z.leb %s %s)" (term ctx ~state b) (term ctx ~state a)
      | Ir.Other "ite", [ c; a; b ] ->
          Printf.sprintf "(if %s then %s else %s)" (bool_expr ctx ~state c)
            (term ctx ~state ?expect a) (term ctx ~state ?expect b)
      | Ir.Other "Set", args -> set_literal ctx ~state ?expect args
      | Ir.Other op, args when Grammar.is_membership_op op -> (
          match Grammar.membership_operands opcode args with
          | Some (x, s) -> membership_bool ctx ~state x s
          | None ->
              Printf.sprintf "(%s%s)" (ident op)
                (String.concat "" (List.map (fun a -> " " ^ term ctx ~state a) args)))
      | Ir.Other "get", [ m; k ] -> (
          match type_of ctx m with
          | Some (TFun _) ->
              Printf.sprintf "(%s %s %s)" (read_helper ctx m) (term ctx ~state m)
                (term ctx ~state k)
          | _ -> Printf.sprintf "(%s %s)" (term ctx ~state m) (term ctx ~state k))
      | Ir.Other "set", [ m; k; v ] ->
          let tag = map_tag ctx m in
          Printf.sprintf "(setMap_%s %s %s %s)" tag (term ctx ~state m)
            (term ctx ~state k) (term ctx ~state v)
      | Ir.Other "field", [ x; Ir.Str { value; _ } ] -> (
          match type_of ctx x with
          | Some t -> (
              match record_name ctx t with
              | Some rname ->
                  Printf.sprintf "(%s %s)" (projection ctx rname value) (term ctx ~state x)
              | None -> raise (Unresolved ("field " ^ value)))
          | None -> raise (Unresolved ("field " ^ value)))
      | Ir.Other "Rec", args -> record_literal ctx ~state ?expect args
      | Ir.Other "with", [ r; Ir.Str { value = field; _ }; v ] ->
          record_update ctx ~state ?expect r field v
      | Ir.Other "variant", [ Ir.Str { value; _ }; _payload ] -> ctor_name ctx value
      | Ir.Other "variant", Ir.Str { value; _ } :: payload ->
          Printf.sprintf "(%s %s)" (ctor_name ctx value)
            (String.concat " " (List.map (term ctx ~state) payload))
      | Ir.Other name, args ->
          (* A call argument carries the callee's declared parameter type.
             A repeated parameter name cannot occur: the decoder rejects it
             before the parse reaches this point. *)
          let params =
            match List.find_opt (fun (n, _, _, _) -> n = name) ctx.funcs with
            | Some (_, _, ps, _) -> ps
            | None -> []
          in
          Printf.sprintf "(%s%s)" (uident ctx name)
            (String.concat ""
               (List.mapi
                  (fun i a ->
                    let arg_expect =
                      match List.nth_opt params i with
                      | Some (_, t) -> Some t
                      | None -> None
                    in
                    " " ^ term ctx ~state ?expect:arg_expect a)
                  args))
      | _ -> "tt")
  | Ir.Lambda _ | Ir.Let _ | Ir.Unknown _ -> "tt"

and set_literal ctx ~state ?expect args =
  let items = List.map (fun a -> term ctx ~state a) args in
  match items with
  | [] -> (
      match set_elem_type ctx expect args with
      | Some t -> Printf.sprintf "(nil : list %s)" (gallina_type ctx t)
      | None -> raise (Unresolved "set literal element type"))
  | _ -> "(" ^ String.concat " :: " items ^ " :: nil)"

(* Record update (section 5.3): project every field of the operand, replace
   the named one and rebuild through the record constructor. *)
and record_update ctx ~state ?expect r field v =
  let rty =
    match type_of ctx r with
    | Some t -> t
    | None -> (
        match expect with
        | Some t -> t
        | None -> raise (Unresolved ("with operand " ^ field)))
  in
  match record_name ctx rty with
  | None -> raise (Unresolved ("with operand " ^ field))
  | Some rname -> (
      match record_fields ctx rty with
      | None -> raise (Unresolved ("with operand " ^ field))
      | Some fields ->
          let parts =
            List.map
              (fun (f, fty) ->
                Printf.sprintf "%s := %s;" (projection ctx rname f)
                  (if f = field then term ctx ~state ~expect:fty v
                   else Printf.sprintf "(%s %s)" (projection ctx rname f) (term ctx ~state r)))
              fields
          in
          "{| " ^ String.concat " " parts ^ " |}")

and record_literal ctx ~state ?expect args =
  let fields = literal_fields args in
  let names = List.map fst fields in
  let ty =
    match expect with
    | Some t -> (
        match (record_name ctx t, record_fields ctx t) with
        | Some n, Some fs
          when List.sort compare (List.map fst fs) = List.sort compare names ->
            Some (n, t)
        | _ -> None)
    | None -> match_by_field_set ctx names
  in
  match ty with
  | Some (rname, t) ->
      let field_ty f =
        match record_fields ctx t with
        | Some fs -> List.assoc_opt f fs
        | None -> None
      in
      let parts =
        List.map
          (fun (f, v) ->
            Printf.sprintf "%s := %s;" (projection ctx rname f)
              (term ctx ~state ?expect:(field_ty f) v))
          fields
      in
      "{| " ^ String.concat " " parts ^ " |}"
  | None -> raise (Unresolved "record literal")

and membership_bool ctx ~state x s =
  Printf.sprintf "(quint_mem_b %s %s %s)" (elem_eqb ctx x) (term ctx ~state x)
    (term ctx ~state s)

and bool_expr ctx ~state (e : Ir.expr) : string =
  match e with
  | Ir.Bool { value; _ } -> if value then "true" else "false"
  | Ir.App { opcode; args; _ } -> (
      match (opcode, args) with
      | Ir.Eq, [ a; b ] -> eq_bool ctx ~state a b
      | Ir.Neq, [ a; b ] -> Printf.sprintf "(quint_not %s)" (eq_bool ctx ~state a b)
      | Ir.And, args -> and_bools (List.map (bool_expr ctx ~state) args)
      | Ir.Or, args -> or_bools (List.map (bool_expr ctx ~state) args)
      | Ir.Not, [ a ] -> Printf.sprintf "(quint_not %s)" (bool_expr ctx ~state a)
      | Ir.Implies, [ a; b ] ->
          Printf.sprintf "(quint_impl %s %s)" (bool_expr ctx ~state a)
            (bool_expr ctx ~state b)
      | Ir.Iff, [ a; b ] ->
          Printf.sprintf "(quint_iff %s %s)" (bool_expr ctx ~state a)
            (bool_expr ctx ~state b)
      | Ir.Other _op, args when Grammar.is_membership_op _op -> (
          match Grammar.membership_operands opcode args with
          | Some (x, s) -> membership_bool ctx ~state x s
          | None -> term ctx ~state e)
      | _ -> term ctx ~state e)
  | _ -> term ctx ~state e

and eq_bool ctx ~state a b =
  let ty =
    match type_of ctx a with
    | Some t -> Some t
    | None -> type_of ctx b
  in
  Printf.sprintf "(%s %s %s)" (eqb_for ctx ty) (term ctx ~state a) (term ctx ~state b)

and and_bools parts =
  match parts with
  | [] -> "true"
  | h :: tl ->
      List.fold_left (fun acc p -> Printf.sprintf "(quint_and %s %s)" acc p) h tl

and or_bools parts =
  match parts with
  | [] -> "false"
  | h :: tl ->
      List.fold_left (fun acc p -> Printf.sprintf "(quint_or %s %s)" acc p) h tl

and prop ctx ~state (e : Ir.expr) : string =
  match e with
  | Ir.Bool { value; _ } -> if value then "True" else "False"
  | Ir.App { opcode; args; _ } -> (
      match (opcode, args) with
      | Ir.Eq, [ a; b ] ->
          Printf.sprintf "(%s = %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Neq, [ a; b ] ->
          Printf.sprintf "(%s <> %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.And, args -> and_props (List.map (prop ctx ~state) args)
      | Ir.Or, args -> or_props (List.map (prop ctx ~state) args)
      | Ir.Not, [ a ] -> Printf.sprintf "(~ %s)" (prop ctx ~state a)
      | Ir.Implies, [ a; b ] ->
          Printf.sprintf "(%s -> %s)" (prop ctx ~state a) (prop ctx ~state b)
      | Ir.Iff, [ a; b ] ->
          Printf.sprintf "(%s <-> %s)" (prop ctx ~state a) (prop ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "ilt" ->
          Printf.sprintf "(%s < %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "ilte" ->
          Printf.sprintf "(%s <= %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "igt" ->
          Printf.sprintf "(%s > %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other op, [ a; b ] when Grammar.canonical op = "igte" ->
          Printf.sprintf "(%s >= %s)" (term ctx ~state a) (term ctx ~state b)
      | Ir.Other _op, args when Grammar.is_membership_op _op -> (
          match Grammar.membership_operands opcode args with
          | Some (x, s) ->
              Printf.sprintf "(quint_mem %s %s)" (term ctx ~state x) (term ctx ~state s)
          | None -> Printf.sprintf "(%s = true)" (bool_expr ctx ~state e))
      | _ -> Printf.sprintf "(%s = true)" (bool_expr ctx ~state e))
  | _ -> Printf.sprintf "(%s = true)" (bool_expr ctx ~state e)

and and_props parts =
  match parts with
  | [] -> "True"
  | h :: tl ->
      List.fold_left (fun acc p -> Printf.sprintf "(%s /\\ %s)" acc p) h tl

and or_props parts =
  match parts with
  | [] -> "False"
  | h :: tl ->
      List.fold_left (fun acc p -> Printf.sprintf "(%s \\/ %s)" acc p) h tl

(* ---- declarations ------------------------------------------------------- *)

let infer_literal_type = function
  | Ir.Int _ -> Some TInt
  | Ir.Bool _ -> Some TBool
  | Ir.Str _ -> Some TStr
  | _ -> None

let pure_consts decls =
  List.filter_map
    (fun (d : Ir.declaration) ->
      match (d.Ir.kind, d.Ir.qualifier, d.Ir.body, d.Ir.params) with
      | Ir.Def, (Some Ir.PureVal | Some Ir.PureDef), Some body, []
        when d.Ir.name <> Grammar.bundle_name -> (
          match d.Ir.type_annotation with
          | Some (Ir.Unknown { raw; _ }) -> Some (d.Ir.name, of_json raw, body)
          | _ -> (
              match infer_literal_type body with
              | Some ty -> Some (d.Ir.name, ty, body)
              | None -> None))
      | _ -> None)
    decls

let ctx_vars decls =
  List.filter_map
    (fun (d : Ir.declaration) ->
      match d.Ir.type_annotation with
      | Some (Ir.Unknown { raw; _ }) when Grammar.is_state_var d -> Some (d.Ir.name, of_json raw)
      | _ -> None)
    decls

(* Parameterised pure definitions: the subset inlines them at use; this
   emitter emits one Definition each and references it by name, so the
   translation of a use site is the same term. *)
let pure_functions decls =
  List.filter_map
    (fun (d : Ir.declaration) ->
      match (d.Ir.kind, d.Ir.qualifier, d.Ir.body, d.Ir.type_annotation, d.Ir.params) with
      | Ir.Def, (Some Ir.PureDef | Some Ir.PureVal), Some body, Some (Ir.Unknown { raw; _ }), _ :: _ -> (
          match of_json raw with
          | TOper (args, res) ->
              let params =
                List.map2
                  (fun (p : Ir.param) ty -> (p.Ir.param_name, ty))
                  d.Ir.params args
              in
              Some (d.Ir.name, res, params, body)
          | _ -> None)
      | _ -> None)
    decls

let body_args (d : Ir.declaration) =
  match Grammar.body_elements d with Some args -> args | None -> []

let is_stutter decls (d : Ir.declaration) =
  let vars = ctx_vars decls in
  let assigns =
    List.filter_map
      (fun e ->
        match Grammar.assign_pair e with
        | Some (name, Ir.Name { name = rhs; _ }) when name = rhs -> Some name
        | _ -> None)
      (body_args d)
  in
  vars <> []
  && List.length assigns = List.length vars
  && List.for_all (fun (n, _) -> List.mem n assigns) vars

(* The step disjunction is a set of actions, so a repeated name contributes one
   Definition and one constructor (section 5.4). *)
let step_action_names (d : Ir.declaration) =
  let raw =
    match d.Ir.body with
    | Some (Ir.App { opcode = Ir.ActionAny; args; _ })
    | Some (Ir.App { opcode = Ir.Or; args; _ }) ->
        List.filter_map (function Ir.Name { name; _ } -> Some name | _ -> None) args
    | _ -> []
  in
  List.fold_left (fun acc n -> if List.mem n acc then acc else acc @ [ n ]) [] raw

(* ---- machine ------------------------------------------------------------ *)

(* A string constant's value: the literal its body reaches through any chain
   of constant names (section 5.2 case 7). The fuel stops a cycle. *)
let rec const_literal ctx fuel name =
  if fuel <= 0 then None
  else
    match List.find_opt (fun (n, _, _) -> n = name) ctx.consts with
    | Some (_, TStr, Ir.Str { value; _ }) -> Some value
    | Some (_, TStr, Ir.Name { name = next; _ }) when next <> name ->
        const_literal ctx (fuel - 1) next
    | _ -> None

let emit_constants ctx buf =
  List.iter
    (fun (name, ty, body) ->
      match ty with
      | TStr -> (
          match const_literal ctx 8 name with
          | Some value ->
              Buffer.add_string buf
                (Printf.sprintf "Definition %s : StrLit := %s.\n" (uident ctx name)
                   (constructor_of ctx value))
          | None -> (
              match body with
              | Ir.Name { name = other; _ } ->
                  Buffer.add_string buf
                    (Printf.sprintf "Definition %s : StrLit := %s.\n" (uident ctx name)
                       (uident ctx other))
              | _ ->
                  Buffer.add_string buf
                    (Printf.sprintf "Definition %s : StrLit := %s.\n" (uident ctx name)
                       (term ctx ~state:"tt" body))))
      | TConst n -> (
          match record_name ctx ty with
          | Some _ ->
              Buffer.add_string buf
                (Printf.sprintf "Definition %s : %s :=\n  %s.\n" (uident ctx name)
                   (gallina_type ctx ty) (term ctx ~state:"tt" ~expect:ty body))
          | None -> (
              match body with
              | Ir.Name { name = cname; _ } ->
                  Buffer.add_string buf
                    (Printf.sprintf "Definition %s : T_%s := %s.\n" (uident ctx name)
                       (ty_name ctx (canon_name ctx n)) (ctor_name ctx cname))
              | Ir.App { opcode = Ir.Other "variant"; args = Ir.Str { value; _ } :: _; _ } ->
                  Buffer.add_string buf
                    (Printf.sprintf "Definition %s : T_%s := %s.\n" (uident ctx name)
                       (ty_name ctx (canon_name ctx n)) (ctor_name ctx value))
              | _ ->
                  Buffer.add_string buf
                    (Printf.sprintf "Definition %s : T_%s := %s.\n" (uident ctx name)
                       (ty_name ctx (canon_name ctx n)) (term ctx ~state:"tt" ~expect:ty body))))
      | TFun _ ->
          Buffer.add_string buf
            (Printf.sprintf "Definition %s : %s :=\n  %s.\n" (uident ctx name)
               (gallina_type ctx ty) (term ctx ~state:"tt" body))
      | _ ->
          Buffer.add_string buf
            (Printf.sprintf "Definition %s : %s := %s.\n" (uident ctx name)
               (gallina_type ctx ty) (term ctx ~state:"tt" body)))
    ctx.consts;
  if ctx.consts <> [] then Buffer.add_char buf '\n'

let emit_functions ctx buf =
  List.iter
    (fun (name, res, params, body) ->
      let ctx = { ctx with params } in
      let params_text =
        String.concat ""
          (List.map
             (fun (p, ty) ->
               Printf.sprintf " (%s : %s)" (ident p) (gallina_type ctx ty))
             params)
      in
      Buffer.add_string buf
        (Printf.sprintf "Definition %s%s : %s :=\n  %s.\n\n" (uident ctx name) params_text
           (gallina_type ctx res)
           (term ctx ~state:"tt" ~expect:res body)))
    ctx.funcs

(* ---- the generated-name space and the escape -------------------------- *)

(* One update helper per map type the file uses (section 5.2 case 5). *)
let map_types ctx =
  let rec collect acc t =
    match t with
    | TFun (a, b) -> add_type (collect (collect acc a) b) (TFun (a, b))
    | TSet e | TList e -> collect acc e
    | TRecord fs | TSum fs -> List.fold_left (fun acc (_, t) -> collect acc t) acc fs
    | _ -> acc
  and add_type acc t =
    if List.exists (fun x -> type_code ctx x = type_code ctx t) acc then acc else acc @ [ t ]
  in
  let acc =
    List.fold_left (fun acc (_, t) -> collect acc t) [] ctx.vars
    |> fun acc -> List.fold_left (fun acc (_, t, _) -> collect acc t) acc ctx.consts
    |> fun acc ->
    List.fold_left
      (fun acc (_, res, params, _) ->
        List.fold_left (fun acc (_, t) -> collect acc t) (collect acc res) params)
      acc ctx.funcs
    |> fun acc ->
    (* A map reached only through a declared type body registers here too,
       or the read through that field calls an undefined helper. Each body is
       resolved first, and the fold is last so the earlier sources keep the
       emission order the golden artefacts pin. *)
    List.fold_left
      (fun acc (_, t) -> collect acc (resolve_body ctx.types t))
      acc ctx.types
  in
  List.filter (function TFun _ -> true | _ -> false) acc

(* One entry per (name, owner): the same spelling can be generated by two
   owners, and the escape must see both. *)
let add_gen gen owner name =
  if List.mem (name, owner) gen then gen else gen @ [ (name, owner) ]

(* The type layer: the constants, record constructors, sum constructors and
   equality functions one declaration emits. Projections are allocated
   separately because two records can derive one projection spelling. *)
let type_layer_names ctx =
  let g = ref [] in
  let add owner name = g := add_gen !g owner name in
  List.iter
    (fun (name, t) ->
      match t with
      | TSum constructors when canon_name ctx name = name ->
          add ("type:" ^ name) ("T_" ^ ty_name ctx name);
          add ("eqb:" ^ name) ("T_" ^ ty_name ctx name ^ "_eqb");
          List.iter (fun (c, _) -> add ("ctor:" ^ c) (ctor_name ctx c)) constructors
      | TRecord _ when canon_name ctx name = name ->
          add ("type:" ^ name) ("T_" ^ ty_name ctx name);
          add ("mk:" ^ name) ("mk_" ^ ty_name ctx name)
      | TStr | TSet _ -> add ("type:" ^ name) ("T_" ^ ty_name ctx name)
      | _ -> ())
    ctx.types;
  !g

(* Every generated name except the projections. *)
let base_generated_names ctx =
  let g = ref (type_layer_names ctx) in
  let add owner name = g := add_gen !g owner name in
  if ctx.str_values <> [] then begin
    add "strlit" "StrLit";
    add "strlit" "StrLit_eqb";
    List.iter (fun (v, c) -> add ("str:" ^ v) c) ctx.str_values
  end;
  List.iter (fun n -> add "machine" n)
    [ "State"; "mkState"; "init_state"; "Next"; "Reachable"; "Reachable_init";
      "Reachable_step" ];
  List.iter (fun (v, _) -> add ("field:" ^ v) (vident ctx v)) ctx.vars;
  List.iter
    (fun (d : Ir.declaration) -> add ("next:" ^ d.Ir.name) ("Next_" ^ uident ctx d.Ir.name))
    ctx.step_actions;
  List.iter
    (fun t ->
      match t with
      | TFun (a, b) ->
          let tag = type_code ctx a ^ "_" ^ type_code ctx b in
          add ("map:" ^ tag) ("map_domain_" ^ tag);
          add ("map:" ^ tag) ("read_map_" ^ tag);
          add ("map:" ^ tag) ("read_map_" ^ tag ^ "_guard");
          add ("map:" ^ tag) ("setMap_" ^ tag)
      | _ -> ())
    (map_types ctx);
  List.iter
    (fun (name, _) ->
      List.iter
        (fun suffix -> add ("lemma:" ^ name ^ ":" ^ suffix) (uident ctx name ^ suffix))
        [ "_holds"; "_init"; "_step"; "_reachable"; "_counterexample"; "_refuted";
          "_obligation" ])
    ctx.properties;
  List.iter (fun (name, _) -> add ("clause:" ^ name) (clause_name ctx name)) ctx.clauses;
  !g

(* Every name the emitter constructs for one entry, each with the owner that
   constructed it, so an identifier can tell its own generated name from one
   another declaration produced. *)
let generated_names ctx =
  base_generated_names ctx
  @ List.concat_map
      (fun (name, t) ->
        match t with
        | TRecord fields when canon_name ctx name = name ->
            List.map (fun (f, _) -> (projection ctx name f, "proj:" ^ name ^ ":" ^ f)) fields
        | _ -> [])
      ctx.types

(* Projections are allocated in emission order against the names already
   generated, so a record whose projection spelling another record took yields
   to a numeric suffix. *)
let alloc_projections ctx =
  let taken = ref (List.map fst (base_generated_names ctx)) in
  let pick base =
    let rec go i =
      let candidate = if i = 0 then base else base ^ string_of_int i in
      if List.mem candidate !taken then go (i + 1) else candidate
    in
    go 0
  in
  let acc = ref [] in
  List.iter
    (fun (name, t) ->
      match t with
      | TRecord fields when canon_name ctx name = name ->
          List.iter
            (fun (f, _) ->
              let n = pick ("f_" ^ ty_name ctx name ^ "_" ^ ident f) in
              taken := !taken @ [ n ];
              acc := !acc @ [ ((name, f), n) ])
            fields
      | _ -> ())
    ctx.types;
  !acc

(* Each role settles in the total order below. A generated-name role escapes
   against the emitter's fixed names, its own previous renderings and the
   renderings the earlier generated-name roles have claimed this round; it does
   not escape against a later role, so an equality goes to the earlier role and
   the later one takes the suffix. Declarations yield: they escape
   against every generated name, so an existing declaration keeps spelling the
   suffixed form it always took. A role's own previous renderings stay in its
   set, so a collision inside one role settles to the suffixes it already had.
   [emit_of] names the rendered form the emitted file carries. *)
let extend_escapes ctx =
  let gens = generated_names ctx in
  let clauses =
    List.map (fun (name, _) -> (("clause:" ^ name), name, fun r -> "st_" ^ r)) ctx.clauses
  in
  let canonical name t =
    match t with TRecord _ | TSum _ -> canon_name ctx name = name | _ -> true
  in
  let types =
    List.filter_map
      (fun (name, t) ->
        if canonical name t then Some (("type:" ^ name), name, fun r -> "T_" ^ r)
        else None)
      ctx.types
  in
  let ctors =
    List.concat_map
      (fun (name, t) ->
        match t with
        | TSum constructors when canon_name ctx name = name ->
            List.map (fun (c, _) -> ("ctor:" ^ c, c, fun r -> r)) constructors
        | _ -> [])
      ctx.types
  in
  let vars = List.map (fun (v, _) -> (("field:" ^ v), v, fun r -> r)) ctx.vars in
  let one name = (("decl:" ^ name), name, fun r -> r) in
  let decls =
    List.map (fun (n, _, _) -> one n) ctx.consts
    @ List.map (fun (n, _, _, _) -> one n) ctx.funcs
    @ List.map (fun (d : Ir.declaration) -> one d.Ir.name) ctx.step_actions
    @ List.map (fun (n, _) -> one n) ctx.properties
  in
  let owners entries = List.map (fun (owner, _, _) -> owner) entries in
  let role_owners =
    owners types @ owners ctors @ owners decls @ owners vars @ owners clauses
  in
  (* The fixed generated names: every constructed name that is not a role's own
     rendering. *)
  let helper =
    List.filter (fun (_, owner) -> not (List.mem owner role_owners)) gens
  in
  let prior entries =
    let os = owners entries in
    List.filter (fun (_, owner) -> List.mem owner os) gens
  in
  let prior_types = prior types in
  let prior_ctors = prior ctors in
  let prior_vars = prior vars in
  let prior_clauses = prior clauses in
  let claimed = ref [] in
  (* Settle one role against [base]; return the role map and its claims. *)
  let settle_role role base entries =
    let taken = ref base in
    let map =
      List.map
        (fun (owner, name, emit_of) ->
          let start =
            match List.assoc_opt name role with Some r -> r | None -> ident name
          in
          let rec pick rendered =
            let emitted = emit_of rendered in
            if List.exists (fun (n, o) -> n = emitted && o <> owner) !taken then
              pick (rendered ^ "_q")
            else rendered
          in
          let rendered = pick start in
          taken := (emit_of rendered, owner) :: !taken;
          (name, rendered))
        entries
    in
    let claims =
      List.map2 (fun (owner, _, emit_of) (_, rendered) -> (emit_of rendered, owner))
        entries map
    in
    (map, claims)
  in
  (* The total role order: types, constructors, declarations, state variables,
     strengthening clauses. A declaration yields, so its claims do not enter the
     set the later roles read. *)
  let et, ct = settle_role ctx.esc_types (helper @ prior_types) types in
  claimed := ct;
  let ec, cc = settle_role ctx.esc_ctors (helper @ prior_ctors @ !claimed) ctors in
  claimed := !claimed @ cc;
  let ed, _ =
    settle_role ctx.esc_decls (helper @ !claimed @ prior_vars @ prior_clauses) decls
  in
  let ev, cv = settle_role ctx.esc_vars (helper @ prior_vars @ !claimed) vars in
  claimed := !claimed @ cv;
  let ecl, _ = settle_role ctx.esc_clauses (helper @ prior_clauses @ !claimed) clauses in
  (et, ec, ed, ev, ecl)

(* The escape and the projection allocation are computed per entry against the
   generated names of that entry, then re-run because an escaped name can move a
   generated name that embeds it (and an allocated projection is a generated
   name). Rounds stop when nothing moves; the bound is the number of names the
   entry carries, because every change appends at least one suffix. Exhaustion
   is a hard failure, never a silent duplicate. *)
exception Escape_unsettled of string

let settle ctx =
  let entry_count =
    List.length ctx.types + List.length ctx.vars + List.length ctx.consts
    + List.length ctx.funcs + List.length ctx.step_actions + List.length ctx.properties
    + List.length ctx.clauses
  in
  let default_bound = entry_count + List.length (base_generated_names ctx) + 4 in
  (* QOCQ_ESCAPE_BOUND overrides the last-resort bound so the exhaustion
     handler is testable; the computed bound stays the default. *)
  let bound =
    match Sys.getenv_opt "QOCQ_ESCAPE_BOUND" with
    | Some s -> (
        match int_of_string_opt s with Some n when n >= 0 -> n | _ -> default_bound)
    | None -> default_bound
  in
  let rec loop rounds ctx =
    if rounds > bound then
      raise
        (Escape_unsettled
           (Printf.sprintf "identifier escape did not settle within %d rounds" bound))
    else
      let et, ec, ed, ev, ecl = extend_escapes ctx in
      let escaped =
        et <> ctx.esc_types || ec <> ctx.esc_ctors || ed <> ctx.esc_decls
        || ev <> ctx.esc_vars || ecl <> ctx.esc_clauses
      in
      let ctx =
        if escaped then
          { ctx with esc_types = et; esc_ctors = ec; esc_decls = ed; esc_vars = ev;
                     esc_clauses = ecl }
        else ctx
      in
      let proj = alloc_projections ctx in
      let moved = proj <> ctx.proj in
      let ctx = if moved then { ctx with proj } else ctx in
      if escaped || moved then loop (rounds + 1) ctx else ctx
  in
  loop 0 ctx

let make_ctx ~path ~selection ?(clauses = []) loaded decls =
  let types = Quint_types.typedefs loaded.Spec.json in
  let raw_vars = ctx_vars decls in
  let raw_consts = pure_consts decls in
  let funcs = pure_functions decls in
  (* Anonymous record and variant types take generated names, and their field
     types are expanded first so every declaration precedes its use. *)
  let vars, types =
    List.fold_left
      (fun (acc, tys) (name, t) ->
        let t', tys' = expand_named_type tys "Rec" name t in
        ((name, t') :: acc, tys'))
      ([], types) raw_vars
    |> fun (vs, tys) -> (List.rev vs, tys)
  in
  let consts, types =
    List.fold_left
      (fun (acc, tys) (name, t, body) ->
        let t', tys' = expand_named_type tys "Rec" name t in
        ((name, t', body) :: acc, tys'))
      ([], types) raw_consts
    |> fun (cs, tys) -> (List.rev cs, tys)
  in
  let funcs, types =
    List.fold_left
      (fun (acc, tys) (name, res, params, body) ->
        let params', tys' =
          List.fold_left
            (fun (ps, tys) (p, t) ->
              let t', tys' = expand_named_type tys "Rec" (name ^ "_" ^ p) t in
              ((p, t') :: ps, tys'))
            ([], tys) params
        in
        let res', tys'' = expand_named_type tys' "Rec" (name ^ "_res") res in
        ((name, res', List.rev params', body) :: acc, tys''))
      ([], types) funcs
    |> fun (fs, tys) -> (List.rev fs, tys)
  in
  let str_values = str_value_constructors decls in
  let init = List.find_opt (Grammar.is_action_named Grammar.init_name) decls in
  let step = List.find_opt (Grammar.is_action_named Grammar.step_name) decls in
  let step_names = match step with Some d -> step_action_names d | None -> [] in
  let step_actions =
    List.filter_map
      (fun n ->
        match Grammar.decl_by_name decls n with
        | Some d when not (is_stutter decls d) -> Some d
        | _ -> None)
      step_names
  in
  let property_decls = List.filter (fun (d : Ir.declaration) -> List.mem d.Ir.name selection) decls in
  let properties =
    List.filter_map
      (fun (d : Ir.declaration) ->
        match d.Ir.body with Some b -> Some (d.Ir.name, b) | None -> None)
      property_decls
  in
  let observations =
    List.filter_map
      (fun (d : Ir.declaration) ->
        match d.Ir.qualifier with Some Ir.Observation -> Some d.Ir.name | _ -> None)
      property_decls
  in
  settle
    { path; types; vars; params = []; consts; funcs; str_values; decls; init; step_actions;
      properties; observations; clauses; canon = canonical_names types;
      esc_types = []; esc_ctors = []; esc_decls = []; esc_vars = []; esc_clauses = [];
      proj = [] }

(* The domain guard of a map read (section 5.2 case 5, D-11). The embedding
   stores no domain, so the guard is the key's membership in the key type's
   value set, stated once per key type and discharged by the read lemma. *)
let guard_body ctx a =
  match resolve_body ctx.types a with
  | TInt -> "quint_in_range k k k = true"
  | TBool -> "In k (true :: false :: nil)"
  | TSum constructors ->
      "In k (" ^ String.concat " :: " (List.map fst constructors) ^ " :: nil)"
  | TStr -> (
      match ctx.str_values with
      | [] -> "True"
      | vs -> "In k (" ^ String.concat " :: " (List.map snd vs) ^ " :: nil)")
  | _ -> "True"

let emit_map_helpers ctx buf =
  List.iter
    (fun t ->
      match t with
      | TFun (a, b) ->
          let tag = type_code ctx a ^ "_" ^ type_code ctx b in
          Buffer.add_string buf
            (Printf.sprintf
               "Definition map_domain_%s (k : %s) : Prop :=\n  %s.\n\n"
               tag (gallina_type ctx a) (guard_body ctx a));
          Buffer.add_string buf
            (Printf.sprintf
               "Definition read_map_%s (m : %s -> %s) (k : %s) : %s :=\n  m k.\n\n"
               tag (gallina_type ctx a) (gallina_type ctx b) (gallina_type ctx a)
               (gallina_type ctx b));
          Buffer.add_string buf
            (Printf.sprintf
               "Lemma read_map_%s_guard : forall (m : %s -> %s) (k : %s),\n  map_domain_%s k -> read_map_%s m k = m k.\nProof. intros. reflexivity. Qed.\n\n"
               tag (gallina_type ctx a) (gallina_type ctx b) (gallina_type ctx a) tag
               tag);
          Buffer.add_string buf
            (Printf.sprintf
               "Definition setMap_%s (m : %s -> %s) (k : %s) (v : %s) : %s -> %s :=\n  fun x => if %s x k then v else m x.\n\n"
               tag (gallina_type ctx a) (gallina_type ctx b) (gallina_type ctx a)
               (gallina_type ctx b) (gallina_type ctx a) (gallina_type ctx b)
               (eqb_for ctx (Some a)))
      | _ -> ())
    (map_types ctx)

let draw_element_type ctx set =
  match draw_elem_type ctx set with
  | Some t -> gallina_type ctx t
  | None -> raise (Unresolved "nondet draw element type")

let draw_params ctx draws =
  String.concat ""
    (List.map
       (fun (n, set) -> Printf.sprintf " (%s : %s)" (ident n) (draw_element_type ctx set))
       draws)

let set_term ctx set =
  match set with
  | Ir.App { opcode = Ir.Other "Set"; args; _ } ->
      let items = List.map (fun a -> term ctx ~state:"tt" a) args in
      let elem = draw_element_type ctx set in
      (match items with
      | [] -> Printf.sprintf "(nil : list %s)" elem
      | _ -> "(" ^ String.concat " :: " items ^ " :: nil)")
  | Ir.Name { name; _ } -> uident ctx name
  | _ -> raise (Unresolved "draw operand set")

let build_state ctx ~state assignments =
  let fields =
    List.map
      (fun (v, ty) ->
        match List.assoc_opt v assignments with
        | Some rhs -> term ctx ~state ~expect:ty rhs
        | None -> Printf.sprintf "(%s %s)" (vident ctx v) state)
      ctx.vars
  in
  Printf.sprintf "(mkState %s)" (String.concat " " fields)

let state_type buf ctx =
  Buffer.add_string buf "Record State : Type := mkState {\n";
  List.iteri
    (fun i (name, ty) ->
      Buffer.add_string buf
        (Printf.sprintf "  %s : %s%s\n" (vident ctx name) (gallina_type ctx ty)
           (if i = List.length ctx.vars - 1 then "" else ";")))
    ctx.vars;
  Buffer.add_string buf "}.\n\n"

let draws_of decl =
  let rec lets (e : Ir.expr) acc =
    match e with
    | Ir.Let { binder; binder_body; body; _ } ->
        (match binder_body with
        | Ir.App { opcode = Ir.Other "oneOf"; args = [ set ]; _ } ->
            lets body ((binder, set) :: acc)
        | _ -> lets body acc)
    | Ir.App { args; _ } ->
        List.fold_left
          (fun acc a ->
            match a with
            | Ir.Let { binder; binder_body; _ } -> (
                match binder_body with
                | Ir.App { opcode = Ir.Other "oneOf"; args = [ set ]; _ } ->
                    (binder, set) :: acc
                | _ -> acc)
            | _ -> acc)
          acc args
    | _ -> acc
  in
  match decl.Ir.body with Some body -> List.rev (lets body []) | None -> []

let assign_map decl = List.filter_map Grammar.assign_pair (body_args decl)

let guards_of decl =
  List.filter
    (fun e ->
      (match e with Ir.Let _ -> false | _ -> true) && not (Grammar.is_assignment e))
    (body_args decl)

let draw_premises ctx ~state draws =
  String.concat ""
    (List.map
       (fun (n, set) ->
         Printf.sprintf "forall (%s : %s), In %s %s -> " (ident n)
           (draw_element_type ctx set) (ident n) (set_term ctx set))
       draws)

let draw_args draws =
  String.concat "" (List.map (fun (n, _) -> " " ^ ident n) draws)

let init_guards ctx =
  match ctx.init with
  | Some d -> guards_of d
  | None -> []

let emit_machine ctx buf =
  state_type buf ctx;
  emit_constants ctx buf;
  emit_map_helpers ctx buf;
  emit_functions ctx buf;
  (match ctx.init with
  | None -> ()
  | Some d ->
      let draws = draws_of d in
      let assignments = assign_map d in
      Buffer.add_string buf
        (Printf.sprintf "Definition init_state%s : State :=\n  %s.\n\n"
           (draw_params ctx draws)
           (build_state ctx ~state:"tt" assignments)));
  (* One Definition per step-disjunct action other than the init action and a
     dropped stutter action (section 5.4). *)
  List.iter
    (fun d ->
      if d.Ir.name <> Grammar.init_name then begin
        let draws = draws_of d in
        let assignments = assign_map d in
        Buffer.add_string buf
          (Printf.sprintf "Definition %s%s (s : State) : State :=\n  %s.\n\n"
             (uident ctx d.Ir.name) (draw_params ctx draws)
             (build_state ctx ~state:"s" assignments))
      end)
    ctx.step_actions;
  if ctx.step_actions = [] then
    (* A step action that disjoins only a stutter action contributes no
       constructor; the relation is still declared, and closed. *)
    Buffer.add_string buf "Inductive Next : State -> State -> Prop := .\n"
  else begin
    Buffer.add_string buf "Inductive Next : State -> State -> Prop :=\n";
    List.iteri
      (fun i d ->
        let last = i = List.length ctx.step_actions - 1 in
        let draws = draws_of d in
        let guards = guards_of d in
        let guard_premises =
          String.concat "" (List.map (fun g -> prop ctx ~state:"s" g ^ " -> ") guards)
        in
        let line =
          if d.Ir.name = Grammar.init_name then
            (* The init action's constructor concludes over the construction,
               never over a Definition (section 5.4, SP-15). *)
            let call =
              match draws with
              | [] -> "init_state"
              | _ -> Printf.sprintf "(init_state%s)" (draw_args draws)
            in
            Printf.sprintf "| Next_%s : forall s, %s%sNext s %s"
              (uident ctx d.Ir.name) (draw_premises ctx ~state:"s" draws) guard_premises
              call
          else
            Printf.sprintf "| Next_%s : forall s, %s%sNext s (%s%s s)"
              (uident ctx d.Ir.name) (draw_premises ctx ~state:"s" draws) guard_premises
              (uident ctx d.Ir.name) (draw_args draws)
        in
        Buffer.add_string buf (line ^ if last then ".\n" else "\n"))
      ctx.step_actions
  end;
  Buffer.add_char buf '\n';
  (match ctx.init with
  | None ->
      Buffer.add_string buf
        "Inductive Reachable : State -> Prop :=\n\
         | Reachable_init : Reachable init_state\n\
         | Reachable_step : forall s s', Reachable s -> Next s s' -> Reachable s'.\n\n"
  | Some d ->
      let draws = draws_of d in
      let guards = guards_of d in
      let premises =
        draw_premises ctx ~state:"tt" draws
        ^ String.concat "" (List.map (fun g -> prop ctx ~state:"tt" g ^ " -> ") guards)
      in
      let call =
        match draws with
        | [] -> "init_state"
        | _ -> Printf.sprintf "(init_state%s)" (draw_args draws)
      in
      Buffer.add_string buf
        (Printf.sprintf
           "Inductive Reachable : State -> Prop :=\n\
            | Reachable_init : %sReachable %s\n\
            | Reachable_step : forall s s', Reachable s -> Next s s' -> Reachable s'.\n\n"
           premises call))

(* The Definition per selected property. *)
let emit_clause_defs ctx buf =
  List.iter
    (fun (name, body) ->
      Buffer.add_string buf
        (Printf.sprintf "Definition %s (s : State) : Prop :=\n  %s.\n\n"
           (clause_name ctx name) (prop ctx ~state:"s" body)))
    ctx.clauses

let emit_property_defs ctx buf props =
  List.iter
    (fun (name, body) ->
      let base = prop ctx ~state:"s" body in
      let conjoined =
        if List.mem name ctx.observations then base
        else
          List.fold_left
            (fun acc (cname, _) ->
              Printf.sprintf "(%s /\\ %s s)" acc (clause_name ctx cname))
            base ctx.clauses
      in
      Buffer.add_string buf
        (Printf.sprintf "Definition %s (s : State) : Prop :=\n  %s.\n\n"
           (uident ctx name) conjoined))
    props

(* The prelude every proof attempt compiles against. *)
let prelude ?only ctx =
  let props =
    match only with
    | None -> ctx.properties
    | Some names -> List.filter (fun (n, _) -> List.mem n names) ctx.properties
  in
  let buf = Buffer.create 4096 in
  Buffer.add_string buf
    "From Stdlib Require Import ZArith Lia List.\nRequire Import quint_semantics.\n\nOpen Scope Z_scope.\n\n";
  (* The closed-literal enumeration precedes the type declarations: a declared
     set of str names StrLit in its Definition. *)
  emit_strlit ctx buf;
  emit_types ctx buf;
  emit_machine ctx buf;
  emit_clause_defs ctx buf;
  emit_property_defs ctx buf props;
  Buffer.contents buf
