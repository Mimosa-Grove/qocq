(* Qocq classification: the accept-iff subset of section 5.
   Licence: AGPL-3.0-or-later.
   Why: one total classification over the typed IR, ranked per section 5.5.
   See sections 5.1 to 5.7. *)

(* Identifier-escape exhaustion surfaces from the emitter's settlement when the
   classify boundary builds the emit context. The driver reports it as a named
   diagnostic, never as an uncaught runtime exception. *)
exception Escape_exhausted of string

type verdict = Emit | Refuse

type result = {
  verdict : verdict;
  code : string option;
  detail : string option;
  constructs : string list;
  properties : int;
  selected : string list;   (* every selected property, source order *)
  selection : string list;  (* the command-line names, in the order given *)
  unresolved : string list;
}

type offender = {
  o_kind : string;
  o_name : string;
  o_start : Ir.position;
}

let qualifier_name (d : Ir.declaration) =
  match d.Ir.qualifier with
  | Some Ir.PureDef -> "pure def"
  | Some Ir.PureVal -> "pure val"
  | Some Ir.Action -> "action"
  | Some Ir.Val -> "val"
  | Some Ir.Temporal -> "temporal"
  | Some Ir.Run -> "run"
  | Some Ir.PlainDef -> "def"
  | Some Ir.Invariant -> "invariant"
  | Some Ir.Observation -> "observation"
  | Some (Ir.OtherQualifier q) -> q
  | None -> "def"

let offender_of_decl (d : Ir.declaration) =
  {
    o_kind =
      (match d.Ir.kind with
      | Ir.Var -> "var"
      | Ir.Const -> "const"
      | Ir.TypeDef -> "type"
      | Ir.Def -> qualifier_name d
      | Ir.NonSubject (Ir.Import _) -> "import"
      | Ir.NonSubject (Ir.Instance _) -> "instance"
      | Ir.NonSubject (Ir.Export _) -> "export"
      | Ir.NonSubject (Ir.Assume _) -> "assume"
      | Ir.NonSubject (Ir.Unmodelled { kind }) -> kind);
    o_name = d.Ir.name;
    o_start = d.Ir.decl_span.Ir.start_pos;
  }

let offender_text (o : offender) path =
  Printf.sprintf "%s %s at %s:%d:%d" o.o_kind o.o_name path
    (o.o_start.Ir.line + 1) (o.o_start.Ir.column + 1)

(* ---- expression helpers ------------------------------------------------- *)

let rec iter_expr f (e : Ir.expr) =
  f e;
  match e with
  | Ir.App { args; _ } -> List.iter (iter_expr f) args
  | Ir.Lambda { body; _ } -> iter_expr f body
  | Ir.Let { binder_body; body; _ } ->
      iter_expr f binder_body;
      iter_expr f body
  | Ir.Name _ | Ir.Str _ | Ir.Int _ | Ir.Bool _ | Ir.Unknown _ -> ()

let opname (e : Ir.expr) =
  match e with Ir.App { opcode; _ } -> Some (Ir.string_of_opcode opcode) | _ -> None

let is_op name e = match opname e with Some o -> o = name | None -> false

let args_of = function Ir.App { args; _ } -> args | _ -> []

let rec names_in (e : Ir.expr) : string list =
  match e with
  | Ir.Name { name; _ } -> [ name ]
  | Ir.App { args; _ } -> List.concat_map names_in args
  | Ir.Lambda { body; _ } -> names_in body
  | Ir.Let { binder_body; body; _ } -> names_in binder_body @ names_in body
  | Ir.Str _ | Ir.Int _ | Ir.Bool _ | Ir.Unknown _ -> []

(* Names read by an expression: an assignment's target is a write, and a
   let binder is local. *)
let rec read_names (e : Ir.expr) : string list =
  match e with
  | Ir.Name { name; _ } -> [ name ]
  | Ir.App { opcode = Ir.Assign; args = [ _target; rhs ]; _ } -> read_names rhs
  | Ir.App { opcode = Ir.Other "oneOf"; args = [ set ]; _ } -> read_names set
  | Ir.App { args; _ } -> List.concat_map read_names args
  | Ir.Lambda { body; _ } -> read_names body
  | Ir.Let { binder; binder_body; body; _ } ->
      read_names binder_body
      @ List.filter (fun n -> n <> binder) (read_names body)
  | Ir.Str _ | Ir.Int _ | Ir.Bool _ | Ir.Unknown _ -> []

let names_in_list args = List.concat_map names_in args

let has_op ops (e : Ir.expr) =
  let found = ref false in
  iter_expr
    (fun node ->
      if match opname node with Some o -> List.mem o ops | None -> false then
        found := true)
    e;
  !found

(* A nondeterministic draw or a quantifier over a constructed range. *)
let has_universe_draw (e : Ir.expr) =
  let universe = ref false in
  iter_expr
    (fun node ->
      match opname node with
      | Some ("oneOf" | "forall" | "exists" | "map") ->
          if List.exists (has_op [ "to" ]) (args_of node) then universe := true
      | _ -> ())
    e;
  !universe

let has_lambda (e : Ir.expr) =
  let found = ref false in
  iter_expr (fun n -> match n with Ir.Lambda _ -> found := true | _ -> ()) e;
  !found

let collection_ops =
  [ "filter"; "map"; "fold"; "exists"; "forall"; "size"; "union"; "intersect";
    "difference"; "exclude"; "powerset"; "flatten"; "subseteq" ]

let arith_ops = [ "div"; "mod"; "pow"; "idiv"; "imod"; "ipow" ]

(* ---- type trees --------------------------------------------------------- *)

(* A sum type's constructor carrier: a nullary constructor carries nothing. *)
let nullary_carrier = function
  | Quint_types.TEmpty | Quint_types.TSum [] -> true
  | _ -> false

let type_has_list (t : Quint_types.ty) =
  let rec go = function
    | Quint_types.TList _ -> true
    | Quint_types.TSet e -> go e
    | Quint_types.TFun (a, b) -> go a || go b
    | Quint_types.TOper (args, r) -> List.exists go args || go r
    | Quint_types.TRecord fs | Quint_types.TSum fs -> List.exists (fun (_, t) -> go t) fs
    | _ -> false
  in
  go t

(* A type alias is resolved before the checks run, so a refused element type
   cannot hide behind a name. The descent is the shared grammar fact, so
   classification and emission resolve a name to the same body at any depth. *)
let resolve_aliases (types : (string * Quint_types.ty) list) (t : Quint_types.ty) =
  Grammar.resolve_deep types t

(* A set element is refused when it is a record, an integer or a set (5.5
   rank 12). The predicate on the element is unchanged; the search reaches
   every TSet node in the annotation tree, including TOper arguments, TFun
   arguments and record fields. *)
let set_element_bad = function
  | Quint_types.TRecord _ | Quint_types.TInt | Quint_types.TSet _ -> true
  | _ -> false

let rec type_has_bad_set_elem = function
  | Quint_types.TSet e -> set_element_bad e
  | Quint_types.TList e -> type_has_bad_set_elem e
  | Quint_types.TFun (a, b) -> type_has_bad_set_elem a || type_has_bad_set_elem b
  | Quint_types.TOper (args, r) ->
      List.exists type_has_bad_set_elem args || type_has_bad_set_elem r
  | Quint_types.TRecord fs | Quint_types.TSum fs ->
      List.exists (fun (_, t) -> type_has_bad_set_elem t) fs
  | _ -> false

(* A str map key is a TFun node whose argument is str (5.2 case 5). The
   search reaches every TFun node, not only the annotation's root. *)
let rec type_has_str_key = function
  | Quint_types.TFun (Quint_types.TStr, _) -> true
  | Quint_types.TSet e | Quint_types.TList e -> type_has_str_key e
  | Quint_types.TFun (a, b) -> type_has_str_key a || type_has_str_key b
  | Quint_types.TOper (args, r) -> List.exists type_has_str_key args || type_has_str_key r
  | Quint_types.TRecord fs | Quint_types.TSum fs ->
      List.exists (fun (_, t) -> type_has_str_key t) fs
  | _ -> false

(* A map's key and value are section 5.2 cases 1 to 3 (case 5): an integer, a
   boolean, or a declared nullary sum type. Both sides are resolved first, so
   an alias cannot hide a record, a set or an open string behind a name. *)
let map_side_ok = function
  | Quint_types.TInt | Quint_types.TBool -> true
  | Quint_types.TSum constructors ->
      List.for_all (fun (_, carrier) -> nullary_carrier carrier) constructors
  | _ -> false

(* Every TFun node in the annotation tree is a map type, and case 5 restricts
   both of its sides. The search reaches TOper arguments, record fields and set
   elements, not only the annotation's root. *)
let rec type_has_bad_map_row types t =
  match t with
  | Quint_types.TFun (k, v) ->
      let side t = map_side_ok (resolve_aliases types t) in
      (not (side k)) || (not (side v))
      || type_has_bad_map_row types k || type_has_bad_map_row types v
  | Quint_types.TSet e | Quint_types.TList e -> type_has_bad_map_row types e
  | Quint_types.TOper (args, r) ->
      List.exists (type_has_bad_map_row types) args || type_has_bad_map_row types r
  | Quint_types.TRecord fs | Quint_types.TSum fs ->
      List.exists (fun (_, t) -> type_has_bad_map_row types t) fs
  | _ -> false

(* A str node anywhere in an annotation tree: a parameter or result type, a
   record field, a set element and a map side. Section 5.2 case 7 governs each
   of them, and admission needs the module's closed-literal value set. *)
let rec type_has_str = function
  | Quint_types.TStr -> true
  | Quint_types.TSet e | Quint_types.TList e -> type_has_str e
  | Quint_types.TFun (a, b) -> type_has_str a || type_has_str b
  | Quint_types.TOper (args, r) -> List.exists type_has_str args || type_has_str r
  | Quint_types.TRecord fs | Quint_types.TSum fs ->
      List.exists (fun (_, t) -> type_has_str t) fs
  | _ -> false

(* The whole annotation tree is checked, parameters included: the decoder
   carries a pure definition's parameter types inside its TOper annotation
   and beside each parameter, so both positions reach the same predicates.
   [closed_str] is the module-level fact the closed-literal rule needs: the
   module carries at least one string literal or string constant. *)
let check_annotation types ~closed_str (report : string -> unit) t_annot =
  match t_annot with
  | Some (Ir.Unknown { raw; _ }) ->
      let t = resolve_aliases types (Quint_types.of_json raw) in
      if type_has_list t then report "R-TYPE-LIST";
      if type_has_bad_set_elem t then report "R-TYPE-SET-ELEM";
      if type_has_str_key t then report "R-TYPE-STR-OPEN";
      if (not closed_str) && type_has_str t then report "R-TYPE-STR-OPEN";
      if type_has_bad_map_row types t then report "R-CONSTRUCT"
  | _ -> ()

(* ---- the closed subset's own analyses (section 5.3) --------------------- *)

type tenv = {
  tys : (string * Quint_types.ty) list;   (* declared type bodies *)
  names : (string * Quint_types.ty) list; (* state variables and constants *)
  bodies : (string * Ir.expr) list;       (* nullary constant bodies *)
  set_consts : string list;               (* constants whose body is a set literal *)
}

let resolve_ty env t = Grammar.resolve_body env.tys t

(* A pure definition's parameters join the type environment of its own
   declaration only, so the body-level refusals (str operations, record
   equality, the closed-string write rule) see the parameter types. *)
let param_type env (p : Ir.param) =
  match p.Ir.param_type with
  | Some (Ir.Unknown { raw; _ }) -> Some (resolve_aliases env.tys (Quint_types.of_json raw))
  | _ -> None

let with_params env (d : Ir.declaration) =
  let ps =
    List.filter_map
      (fun (p : Ir.param) -> Option.map (fun t -> (p.Ir.param_name, t)) (param_type env p))
      d.Ir.params
  in
  if ps = [] then env else { env with names = ps @ env.names }

(* A name resolves against the constant bodies first, so an unannotated
   nullary constant carries the type its body infers; the annotation is the
   fallback for a declaration with no body. The fuel stops a constant cycle. *)
let rec ty_of_fuel fuel env (e : Ir.expr) : Quint_types.ty option =
  if fuel <= 0 then None
  else
    let ty_of env e = ty_of_fuel (fuel - 1) env e in
    match e with
    | Ir.Int _ -> Some Quint_types.TInt
    | Ir.Bool _ -> Some Quint_types.TBool
    | Ir.Str _ -> Some Quint_types.TStr
    | Ir.Name { name; _ } -> (
        match List.assoc_opt name env.bodies with
        | Some body -> ty_of env body
        | None -> List.assoc_opt name env.names)
    | Ir.Let { body; _ } -> ty_of env body
    | Ir.App { opcode; args; _ } -> (
        match (opcode, args) with
        | Ir.Other "field", [ x; Ir.Str { value; _ } ] -> (
            match ty_of env x with
            | Some t -> (
                match resolve_ty env t with
                | Quint_types.TRecord fs -> List.assoc_opt value fs
                | _ -> None)
            | None -> None)
        | Ir.Other "get", m :: _ -> (
            match ty_of env m with Some (Quint_types.TFun (_, v)) -> Some v | _ -> None)
        | Ir.Other "set", m :: _ -> ty_of env m
        | Ir.Other "ite", [ _; a; _ ] -> ty_of env a
        | Ir.Other op, _
          when List.mem (Grammar.canonical op) Grammar.int_ops ->
            if List.exists (fun x -> ty_of env x = Some Quint_types.TStr) args then
              Some Quint_types.TStr
            else Some Quint_types.TInt
        | Ir.Other "Set", first :: _ ->
            Option.map (fun t -> Quint_types.TSet t) (ty_of env first)
        | (Ir.Eq | Ir.Neq | Ir.And | Ir.Or | Ir.Not | Ir.Implies | Ir.Iff), _ ->
            Some Quint_types.TBool
        | Ir.Other op, _
          when List.mem (Grammar.canonical op) Grammar.bool_ops ->
            Some Quint_types.TBool
        | _ -> None)
    | Ir.Lambda _ | Ir.Unknown _ -> None

let ty_of env (e : Ir.expr) : Quint_types.ty option = ty_of_fuel 8 env e

let is_str env e = ty_of env e = Some Quint_types.TStr

let is_recordish env e =
  match ty_of env e with
  | Some t -> (
      match resolve_ty env t with
      | Quint_types.TRecord _ | Quint_types.TFun _ -> true
      | _ -> false)
  | None -> false

(* A set-typed expression: the set-equality refusal of section 5.3 and D-10
   reads the operand types, so the test resolves an alias to its body. Only an
   admitted set type counts: a set whose element type ranks 12 is already
   refused at its own family code, and section 9.2's rank rule keeps that code
   rather than reporting the equality a second time. *)
let is_set env e =
  match ty_of env e with
  | Some t -> (
      match resolve_ty env t with
      | Quint_types.TSet elem -> not (set_element_bad (resolve_ty env elem))
      | _ -> false)
  | None -> false

(* The body of a type declaration matches a section 5.1 row when it is one of
   the three the rows write out, or a declared set type (5.2 case 4). An alias
   (a body that names another type) and a scalar body match none, and a sum
   row admits nullary constructors only. *)
let type_row_ok = function
  | Quint_types.TSum constructors ->
      List.for_all (fun (_, carrier) -> nullary_carrier carrier) constructors
  | Quint_types.TRecord _ | Quint_types.TStr | Quint_types.TSet _ -> true
  | _ -> false

(* A nullary pure form with no annotation carries its value in its body, so
   the body must be a literal or a set literal for the constant table to hold
   it (section 5.1's `pure val NAME = c` row). *)
let literal_or_set = function
  | Ir.Int _ | Ir.Bool _ | Ir.Str _ -> true
  | Ir.App { opcode = Ir.Other "Set"; _ } -> true
  | _ -> false

(* A string literal carries interpolation when its text holds the form the
   decoder leaves in the literal (the parse IR has no node for it). The
   derivation is shared with emission, so classification and emission agree
   on which nodes are values. *)
let has_interpolation = Strlits.has_interpolation

let is_str_literal e = match e with Ir.Str { value; _ } -> not (has_interpolation value) | _ -> false

(* The closed-literal value set of a string expression: a literal, a nullary
   constant, a nondet binding over such values, or an if/else over them. *)
let rec closed_str env binders (e : Ir.expr) =
  match e with
  | Ir.Str { value; _ } -> not (has_interpolation value)
  | Ir.Name { name; _ } -> (
      match List.assoc_opt name binders with
      | Some set -> closed_set env binders set
      | None -> (
          match List.assoc_opt name env.bodies with
          | Some body -> closed_str env binders body
          | None -> false))
  | Ir.App { opcode = Ir.Other "ite"; args = [ _; a; b ]; _ } ->
      closed_str env binders a && closed_str env binders b
  | _ -> false

and closed_set env binders (set : Ir.expr) =
  match set with
  | Ir.App { opcode = Ir.Other "Set"; args; _ } ->
      List.for_all (closed_str env binders) args
  | Ir.Name { name; _ } -> (
      match List.assoc_opt name env.bodies with
      | Some body -> closed_set env binders body
      | None -> false)
  | _ -> false

let set_const_names decls =
  let is_set_literal = function
    | Ir.App { opcode = Ir.Other "Set"; _ } -> true
    | _ -> false
  in
  let raw =
    List.filter_map
      (fun (d : Ir.declaration) ->
        match (d.Ir.kind, d.Ir.qualifier, d.Ir.body, d.Ir.params) with
        | Ir.Def, (Some Ir.PureVal | Some Ir.PureDef), Some b, [] when is_set_literal b ->
            Some d.Ir.name
        | _ -> None)
      decls
  in
  let rec closure acc =
    let next =
      List.filter_map
        (fun (d : Ir.declaration) ->
          match d.Ir.body with
          | Some (Ir.Name { name; _ })
            when List.mem name acc && not (List.mem d.Ir.name acc) ->
              Some d.Ir.name
          | _ -> None)
        decls
    in
    if next = [] then acc else closure (acc @ next)
  in
  closure raw

let computed_receiver env (e : Ir.expr) =
  match e with
  | Ir.App { opcode = Ir.Other "Set"; _ } -> false
  | Ir.Name { name; _ } -> not (List.mem name env.set_consts)
  | _ -> true

(* Visit every expression node except the binder body of a nondet binding,
   whose `oneOf` is the accepted draw form (section 5.1). A `oneOf` anywhere
   else matches no row. *)
let rec walk_nodes f (e : Ir.expr) =
  match e with
  | Ir.Let { binder_body; body; _ } ->
      (match binder_body with
      | Ir.App { opcode = Ir.Other "oneOf"; _ } -> ()
      | other -> walk_nodes f other);
      walk_nodes f body
  | Ir.App { args; _ } ->
      f e;
      List.iter (walk_nodes f) args
  | Ir.Lambda { body; _ } ->
      f e;
      walk_nodes f body
  | node -> f node

(* The subset's accepted opcodes (sections 5.2 to 5.4). Anything else is a
   construct no row admits, and section D-19 closes the domain there. *)
let accepted_ops =
  [ "and"; "or"; "not"; "implies"; "iff"; "eq"; "neq"; "assign"; "actionAll";
    "actionAny"; "iadd"; "add"; "isub"; "sub"; "imul"; "mul"; "iuminus";
    "ineg"; "neg"; "ilt"; "lt"; "ilte"; "le"; "igt"; "gt"; "igte"; "ge";
    "ite"; "Set"; "contains"; "in"; "inM"; "get"; "set"; "field";
    "Rec"; "variant"; "with"; "to" ]

let user_def_names decls =
  List.filter_map
    (fun (d : Ir.declaration) ->
      match (d.Ir.kind, d.Ir.qualifier) with
      | Ir.Def, (Some Ir.PureDef | Some Ir.PureVal) -> Some d.Ir.name
      | _ -> None)
    decls

(* ---- declaration helpers ----------------------------------------------- *)

let qualifier_is q (d : Ir.declaration) = d.Ir.qualifier = Some q

let is_var = Grammar.is_state_var

let definitions_reading_state decls vars =
  let reads = Hashtbl.create 16 in
  List.iter (fun v -> Hashtbl.replace reads v true) vars;
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (d : Ir.declaration) ->
        let already = try Hashtbl.find reads d.Ir.name with Not_found -> false in
        if not already then begin
          let body_reads =
            match d.Ir.body with
            | None -> false
            | Some body ->
                List.exists (fun n -> List.mem n vars) (read_names body)
                || List.exists
                     (fun n ->
                       n <> d.Ir.name
                       && (try Hashtbl.find reads n with Not_found -> false))
                     (read_names body)
          in
          if body_reads then begin
            Hashtbl.replace reads d.Ir.name true;
            changed := true
          end
        end)
      decls
  done;
  reads

(* ---- action bodies ------------------------------------------------------ *)

let is_binding = function Ir.Let _ -> true | _ -> false

let is_membership (e : Ir.expr) =
  match opname e with Some op -> Grammar.is_membership_op op | _ -> false

(* The body shape of section 5.1: a conjunction of assignments, guards and
   nondet bindings, every variable assigned exactly once. *)
let body_shape_ok ~init ~vars ~reads_state (d : Ir.declaration) =
  match Grammar.body_elements d with
  | None -> false
  | Some args ->
      let assigns = List.filter_map Grammar.assign_pair args in
      let assigned_names = List.map fst assigns in
      let coverage =
        List.for_all (fun v -> List.mem v assigned_names) vars
        && List.length assigned_names = List.length vars
        && List.sort_uniq compare assigned_names = List.sort compare vars
      in
      let no_nested_disjunction =
        not (List.exists (fun e -> is_op "actionAny" e) args)
      in
      let init_guard_ok =
        (not init)
        || List.for_all
             (fun e -> Grammar.is_assignment e || is_binding e || is_membership e)
             args
      in
      let reads_ok =
        (not init)
        || not
             (List.exists
                (fun n -> Hashtbl.mem reads_state n)
                (List.concat_map read_names args))
      in
      coverage && no_nested_disjunction && init_guard_ok && reads_ok

(* ---- selection ---------------------------------------------------------- *)

let carrier (d : Ir.declaration) =
  match (d.Ir.kind, d.Ir.qualifier) with
  | Ir.Def, Some (Ir.Invariant | Ir.Observation) -> true
  | Ir.Def, Some Ir.Val -> d.Ir.name <> Grammar.bundle_name && d.Ir.body <> None
  | _ -> false

let bundle_conjuncts (d : Ir.declaration) =
  if d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Val && d.Ir.name = Grammar.bundle_name then
    match d.Ir.body with
    | Some (Ir.App { opcode = Ir.And; args; _ }) ->
        List.filter_map (function Ir.Name { name; _ } -> Some name | _ -> None) args
    | Some (Ir.Name { name; _ }) -> [ name ]
    | _ -> []
  else []

let selection_of ~names decls =
  let uniq_in_order xs =
    List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] xs
  in
  let invariants =
    List.filter_map
      (fun (d : Ir.declaration) ->
        match d.Ir.qualifier with
        | Some (Ir.Invariant | Ir.Observation) when d.Ir.kind = Ir.Def -> Some d.Ir.name
        | _ -> None)
      decls
  in
  let bundle =
    List.concat_map
      (fun d ->
        List.filter
          (fun n -> match Grammar.decl_by_name decls n with Some x -> carrier x | None -> false)
          (bundle_conjuncts d))
      decls
  in
  let named =
    List.filter_map
      (fun n -> match Grammar.decl_by_name decls n with Some d when carrier d -> Some n | _ -> None)
      names
  in
  let selected = uniq_in_order (invariants @ bundle @ named) in
  (selected, List.length selected, named)

(* ---- classification ----------------------------------------------------- *)

let classify ?(names = []) (loaded : Spec.loaded) : result =
  let program = loaded.Spec.program in
  let decls = Spec.source_declarations program in
  let types = Quint_types.typedefs loaded.Spec.json in
  let modules = program.Ir.modules in
  let entry = match Spec.entry_module program with Some m -> m | None -> List.hd modules in
  let module_offender =
    { o_kind = "module"; o_name = entry.Ir.module_name; o_start = entry.Ir.module_span.Ir.start_pos }
  in
  let vars = List.filter_map (fun d -> if is_var d then Some d.Ir.name else None) decls in
  let reads_state = definitions_reading_state decls vars in
  let all_selected, properties, selected_names = selection_of ~names decls in
  (* The decoder carries a sum type's constructors as val-shaped declarations;
     they are not source declarations and are not unselected vals. *)
  let sum_constructors =
    List.concat_map
      (fun (_, t) ->
        match t with Quint_types.TSum cs -> List.map fst cs | _ -> [])
      types
  in
  let unselected_plain_vals =
    List.filter
      (fun (d : Ir.declaration) ->
        d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Val && d.Ir.name <> Grammar.bundle_name
        && d.Ir.body <> None
        && not (List.mem d.Ir.name all_selected)
        && not (List.mem d.Ir.name sum_constructors))
      decls
  in
  (* Construct refusals (section 5.6), in the report's order. *)
  let has_run = List.exists (qualifier_is Ir.Run) decls in
  let has_val_set =
    List.exists
      (fun (d : Ir.declaration) ->
        d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Val && d.Ir.name <> Grammar.bundle_name
        && d.Ir.body <> None
        &&
        match d.Ir.body with
        | Some body ->
            let found = ref false in
            iter_expr
              (fun n ->
                if is_op "Set" n then
                  List.iter
                    (fun arg ->
                      match arg with
                      | Ir.Name { name; _ }
                        when (match Grammar.decl_by_name decls name with
                             | Some x -> carrier x
                             | None -> false) ->
                          found := true
                      | _ -> ())
                    (args_of n))
              body;
            !found
        | None -> false)
      decls
  in
  let constructs =
    (if has_run then [ "R-RUN" ] else [])
    @ (if has_val_set then [ "R-VAL-SET" ] else [])
    @ (if unselected_plain_vals <> [] then [ "R-VAL-UNSELECTED" ] else [])
  in
  let findings = ref [] in
  let add code offender = findings := (code, offender) :: !findings in
  let decl_offender d = offender_of_decl d in
  List.iter (fun d -> if qualifier_is Ir.Temporal d then add "R-TEMPORAL" (decl_offender d)) decls;
  (match modules with _ :: _ :: _ -> add "R-MODULE" module_offender | _ -> ());
  List.iter
    (fun (d : Ir.declaration) ->
      match d.Ir.kind with
      | Ir.NonSubject (Ir.Import _ | Ir.Instance _ | Ir.Export _) ->
          add "R-MODULE" (decl_offender d)
      | _ -> ())
    decls;
  let has_init = List.exists (Grammar.is_action_named Grammar.init_name) decls in
  let has_step = List.exists (Grammar.is_action_named Grammar.step_name) decls in
  if vars = [] || not has_init || not has_step then add "R-NO-MACHINE" module_offender;
  List.iter
    (fun (d : Ir.declaration) ->
      let property =
        d.Ir.kind = Ir.Def
        && (match d.Ir.qualifier with
           | Some (Ir.Invariant | Ir.Observation | Ir.Val) -> true
           | _ -> false)
      in
      if property && d.Ir.params <> [] then add "R-PARAM" (decl_offender d))
    decls;
  List.iter
    (fun (d : Ir.declaration) ->
      match d.Ir.kind with
      | Ir.Const -> add "R-CONST" (decl_offender d)
      | Ir.NonSubject (Ir.Assume _) -> add "R-ASSUME" (decl_offender d)
      | _ -> ())
    decls;
  (* The closed-literal rule of section 5.2 case 7 admits a str type position
     only when the module carries a value set: at least one string literal or
     string constant. The fact comes from the derivation emission uses
     (Strlits), so the classifier cannot count a record or `with` field label
     that emission would not enumerate. *)
  let closed_str_present = Strlits.closed_present decls in
  List.iter
    (fun (d : Ir.declaration) ->
      let report code = add code (decl_offender d) in
      check_annotation types ~closed_str:closed_str_present report d.Ir.type_annotation;
      List.iter
        (fun (p : Ir.param) ->
          check_annotation types ~closed_str:closed_str_present report p.Ir.param_type)
        d.Ir.params)
    decls;
  (* A type declaration is classified on its body (section 5.1's three type
     rows and 5.2 case 4). A body that names another type is an alias, and no
     row admits an alias, so it is refused by R-CONSTRUCT (D-19). The type
     obstructions outrank the alias refusal, so a body that carries a List, a
     refused set element or an open str keeps its family code. *)
  List.iter
    (fun (d : Ir.declaration) ->
      if d.Ir.kind = Ir.TypeDef then
        match List.assoc_opt d.Ir.name types with
        | None -> ()
        | Some body ->
            let resolved = resolve_aliases types body in
            if type_has_list resolved then add "R-TYPE-LIST" (decl_offender d)
            else if type_has_bad_set_elem resolved then
              add "R-TYPE-SET-ELEM" (decl_offender d)
            else if type_has_str_key resolved then
              add "R-TYPE-STR-OPEN" (decl_offender d)
            else if (not closed_str_present) && type_has_str resolved then
              add "R-TYPE-STR-OPEN" (decl_offender d)
            else if type_has_bad_map_row types body then
              add "R-CONSTRUCT" (decl_offender d)
            else if not (type_row_ok body) then
              add "R-CONSTRUCT" (decl_offender d))
    decls;
  (* A pure form that reads a state variable is refused by R-CONSTRUCT: the
     nullary row admits only a state-free body (section 5.1), and the emitted
     Definition of a parameterised form carries no state argument, so the
     subset's inlining sentence has no emission to fall back on. *)
  List.iter
    (fun (d : Ir.declaration) ->
      match (d.Ir.kind, d.Ir.qualifier, d.Ir.params) with
      | Ir.Def, (Some Ir.PureVal | Some Ir.PureDef), _ ->
          if Hashtbl.mem reads_state d.Ir.name then
            add "R-CONSTRUCT" (decl_offender d)
      | _ -> ())
    decls;
  (* An untyped nullary pure form whose body is not a literal or a set literal
     has no value the constant table can carry, so it is never silently
     dropped: R-CONSTRUCT refuses it. *)
  List.iter
    (fun (d : Ir.declaration) ->
      match (d.Ir.kind, d.Ir.qualifier, d.Ir.body, d.Ir.type_annotation, d.Ir.params) with
      | Ir.Def, (Some Ir.PureVal | Some Ir.PureDef), Some body, None, [] ->
          if not (literal_or_set body) then add "R-CONSTRUCT" (decl_offender d)
      | _ -> ())
    decls;
  List.iter
    (fun (d : Ir.declaration) ->
      let construct_refused =
        d.Ir.qualifier = Some Ir.Run
        || (d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Val && d.Ir.name <> Grammar.bundle_name
           && not (List.mem d.Ir.name all_selected))
      in
      if not construct_refused then
        match d.Ir.body with
        | None -> ()
        | Some body ->
            if has_universe_draw body then add "R-EXPR-UNIVERSE" (decl_offender d);
            if has_lambda body || has_op collection_ops body then
              add "R-EXPR-COLLECTION" (decl_offender d);
            if has_op [ "to" ] body then add "R-EXPR-RANGE" (decl_offender d);
            if has_op arith_ops body then add "R-EXPR-ARITH" (decl_offender d);
            if is_op "Map" body || has_op [ "Map" ] body then add "R-CONSTRUCT" (decl_offender d))
    decls;
  List.iter
    (fun (d : Ir.declaration) ->
      if d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.PlainDef then
        add "R-CONSTRUCT" (decl_offender d))
    decls;
  List.iter
    (fun (d : Ir.declaration) ->
      if d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Action then begin
        let init = d.Ir.name = Grammar.init_name in
        let typed = d.Ir.params <> [] || d.Ir.type_annotation <> None in
        let nested =
          match Grammar.body_elements d with
          | Some args -> List.exists (fun e -> is_op "actionAny" e) args
          | None -> false
        in
        let disjunctive =
          match d.Ir.body with
          | Some (Ir.App { opcode = Ir.ActionAny; _ })
          | Some (Ir.App { opcode = Ir.Or; _ }) -> true
          | _ -> false
        in
        let wrong_shape =
          (not disjunctive) && d.Ir.name <> Grammar.step_name && Grammar.body_elements d = None
        in
        (* Section 5.1's step row: exactly one step action, a disjunction of
           named actions. A conjunctive body, an inline action disjunct or a
           disjunct that names no action declaration yields no Next
           constructor, so the row admits none of them. *)
        let step_shape_ok =
          match d.Ir.body with
          | Some (Ir.App { opcode = (Ir.ActionAny | Ir.Or); args; _ }) ->
              args <> []
              && List.for_all
                   (function
                     | Ir.Name { name; _ } -> (
                         match Grammar.decl_by_name decls name with
                         | Some x -> x.Ir.kind = Ir.Def && x.Ir.qualifier = Some Ir.Action
                         | None -> false)
                     | _ -> false)
                   args
          | _ -> false
        in
        let step_refused = d.Ir.name = Grammar.step_name && not step_shape_ok in
        if typed || nested || (disjunctive && d.Ir.name <> Grammar.step_name) || wrong_shape
           || step_refused
           || (d.Ir.name <> Grammar.step_name && not (body_shape_ok ~init ~vars ~reads_state d))
        then add "R-CONSTRUCT" (decl_offender d)
      end)
    decls;
  (* The subset's own analyses (section 5.3, D-19): the closed-literal string
     rule, the computed-receiver qualifier for membership, the string
     operations the subset does not accept, and the total catch-all over the
     accepted opcode set. *)
  let const_bodies =
    List.filter_map
      (fun (d : Ir.declaration) ->
        match (d.Ir.kind, d.Ir.qualifier, d.Ir.body, d.Ir.params) with
        | Ir.Def, (Some Ir.PureVal | Some Ir.PureDef), Some b, [] -> Some (d.Ir.name, b)
        | _ -> None)
      decls
  in
  let name_types =
    List.filter_map
      (fun (d : Ir.declaration) ->
        match d.Ir.type_annotation with
        | Some (Ir.Unknown { raw; _ }) -> Some (d.Ir.name, Quint_types.of_json raw)
        | _ -> None)
      decls
  in
  let env =
    { tys = types; names = name_types; bodies = const_bodies;
      set_consts = set_const_names decls }
  in
  let accepted = accepted_ops @ user_def_names decls in
  List.iter
    (fun (d : Ir.declaration) ->
      let construct_refused =
        d.Ir.qualifier = Some Ir.Run
        || (d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Val && d.Ir.name <> Grammar.bundle_name
           && not (List.mem d.Ir.name all_selected))
      in
      if not construct_refused then
        match d.Ir.body with
        | None -> ()
        | Some body ->
            let env = with_params env d in
            let binders =
              let acc = ref [] in
              iter_expr
                (fun n ->
                  match n with
                  | Ir.Let { binder; binder_body; _ } -> (
                      match binder_body with
                      | Ir.App { opcode = Ir.Other "oneOf"; args = [ set ]; _ } ->
                          acc := (binder, set) :: !acc
                      | _ -> ())
                  | _ -> ())
                body;
              !acc
            in
            walk_nodes
              (fun n ->
                match n with
                | Ir.Str { value; _ } when has_interpolation value ->
                    add "R-TYPE-STR-OPEN" (decl_offender d)
                | Ir.App { opcode; args; _ } -> (
                    let op = Ir.string_of_opcode opcode in
                    (match Grammar.membership_operands opcode args with
                    | Some (_x, receiver) when computed_receiver env receiver ->
                        add "R-EXPR-COLLECTION" (decl_offender d)
                    | _ -> ());
                    if not (List.mem op accepted) then
                      add "R-CONSTRUCT" (decl_offender d);
                    match (opcode, args) with
                    | Ir.Other op, _
                      when Grammar.canonical op = "iadd" && List.exists (is_str env) args ->
                        add "R-TYPE-STR-OPEN" (decl_offender d)
                    | Ir.Other op, _
                      when List.mem (Grammar.canonical op) Grammar.cmp_ops
                           && List.exists (is_str env) args ->
                        add "R-CONSTRUCT" (decl_offender d)
                    | Ir.Other op, [ a ] when Grammar.canonical op = "iuminus" && is_str env a ->
                        add "R-CONSTRUCT" (decl_offender d)
                    | (Ir.Eq | Ir.Neq), [ a; b ]
                      when is_recordish env a || is_recordish env b ->
                        add "R-CONSTRUCT" (decl_offender d)
                    | (Ir.Eq | Ir.Neq), _ when List.exists (is_set env) args ->
                        add "R-EXPR-COLLECTION" (decl_offender d)
                    | Ir.Other "variant", _ :: payload
                      when List.exists
                             (function
                               | Ir.App { opcode = Ir.Other "Tup"; args = _ :: _; _ } -> true
                               | _ -> false)
                             payload ->
                        add "R-CONSTRUCT" (decl_offender d)
                    | _ -> ())
                | _ -> ())
              body;
            (* every value written to a str-typed location is closed *)
            iter_expr
              (fun n ->
                match Grammar.assign_pair n with
                | Some (name, rhs) -> (
                    match List.assoc_opt name env.names with
                    | Some Quint_types.TStr when not (closed_str env binders rhs) -> (
                        match rhs with
                        | Ir.Name { name = same; _ } when same = name -> ()
                        | _ -> add "R-TYPE-STR-OPEN" (decl_offender d))
                    | _ -> ())
                | None -> ())
              body)
    decls;
  (* The construction-site check: every term position whose
     type the emitter reads from context must resolve, and a record literal's
     field set must equal its declared record's. A shape that fails either is
     refused here rather than emitted with a placeholder or a field set that
     does not compile. *)
  let emit_ctx =
    try Emit.make_ctx ~path:loaded.Spec.path ~selection:all_selected loaded decls
    with Emit.Escape_unsettled msg -> raise (Escape_exhausted msg)
  in
  List.iter
    (fun (d : Ir.declaration) ->
      let construct_refused =
        d.Ir.qualifier = Some Ir.Run
        || (d.Ir.kind = Ir.Def && d.Ir.qualifier = Some Ir.Val && d.Ir.name <> Grammar.bundle_name
           && not (List.mem d.Ir.name all_selected))
      in
      if (not construct_refused) && Emit.check_declaration emit_ctx d <> [] then
        add "R-CONSTRUCT" (decl_offender d))
    decls;
  let best =
    List.fold_left
      (fun acc (code, offender) ->
        match acc with
        | None -> Some (code, offender)
        | Some (c0, offender0) ->
            if Qocq.better (Some c0) (Some code) = Some code && code <> c0 then
              Some (code, offender)
            else Some (c0, offender0))
      None !findings
  in
  if Sys.getenv_opt "QOCQ_DEBUG" <> None then
    List.iter
      (fun (code, o) -> Printf.eprintf "DEBUG finding %s %s\n" code (offender_text o loaded.Spec.path))
      (List.rev !findings);
  let verdict, code, detail =
    match best with
    | None -> (Emit, None, None)
    | Some (code, offender) -> (Refuse, Some code, Some (offender_text offender loaded.Spec.path))
  in
  { verdict; code; detail; constructs; properties; selected = all_selected;
    selection = selected_names; unresolved = [] }
