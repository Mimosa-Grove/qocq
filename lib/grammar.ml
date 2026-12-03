(* Qocq grammar facts: the parse-IR facts classification and emission both
   read. Licence: AGPL-3.0-or-later.
   Why: a fact derived in two components can disagree; every fact here has one
   derivation home both components call.
   See sections 5.1 to 5.6. *)

(* ---- declarations ------------------------------------------------------- *)

(* The declaration a name denotes, when the module declares it. *)
let decl_by_name (decls : Ir.declaration list) name =
  List.find_opt (fun (d : Ir.declaration) -> d.Ir.name = name) decls

(* The action declaration with a given name (section 5.4). *)
let is_action_named name (d : Ir.declaration) =
  d.Ir.qualifier = Some Ir.Action && d.Ir.name = name

(* A state variable declaration (section 5.1, `var x: T`). *)
let is_state_var (d : Ir.declaration) = d.Ir.kind = Ir.Var

(* The default property bundle's name (section 5.1, OQ-2): the
   name denotes a bundle, never a constant or a plain property. *)
let bundle_name = "inv"

(* The two actions the machine drives (sections 5.1 and 5.4). *)
let init_name = "init"

let step_name = "step"

(* ---- expression shapes -------------------------------------------------- *)

(* The body reached after unwrapping a chain of nondet bindings. *)
let rec strip_lets (e : Ir.expr) =
  match e with Ir.Let { body; _ } -> strip_lets body | e -> e

(* An assignment: the state variable written and its right-hand side. The
   target is a write, never a read (section 5.1). *)
let assign_pair (e : Ir.expr) =
  match e with
  | Ir.App { opcode = Ir.Assign; args = [ Ir.Name { name; _ }; rhs ]; _ } -> Some (name, rhs)
  | _ -> None

let is_assignment (e : Ir.expr) =
  match e with Ir.App { opcode = Ir.Assign; _ } -> true | _ -> false

(* An action body's top-level elements: the conjuncts of an actionAll, or a
   lone assignment (section 5.1's body shape). *)
let body_elements (d : Ir.declaration) =
  match d.Ir.body with
  | Some body -> (
      match strip_lets body with
      | Ir.App { opcode = Ir.ActionAll; args; _ } -> Some args
      | Ir.App { opcode = Ir.Assign; _ } as assign -> Some [ assign ]
      | _ -> None)
  | None -> None

(* The membership spellings: the decoder carries three, and both components
   reason on the one predicate. *)
let is_membership_op op = List.mem op [ "contains"; "in"; "inM" ]

(* The membership operand order: contains takes (set, element); in and inM
   take (element, set). Returns the element and the set. *)
let membership_operands (opcode : Ir.opcode) (args : Ir.expr list) =
  match (opcode, args) with
  | Ir.Other op, [ a; b ] when is_membership_op op ->
      if op = "contains" then Some (b, a) else Some (a, b)
  | _ -> None

(* ---- types -------------------------------------------------------------- *)

(* The declared body a type name denotes, when the file declares it. *)
let type_body (types : (string * Quint_types.ty) list) name =
  List.assoc_opt name types

(* A type name resolved through the declaration chain, at the head. Quint
   rejects a cyclic type declaration before a tree exists (QNT099), so the
   walk terminates on every input the decoder accepts. *)
let rec resolve_body (types : (string * Quint_types.ty) list) (t : Quint_types.ty) =
  match t with
  | Quint_types.TConst name -> (
      match type_body types name with Some body -> resolve_body types body | None -> t)
  | _ -> t

(* resolve_body at every node of a type tree, so a refused element type cannot
   hide behind a name at any depth. *)
let rec resolve_deep (types : (string * Quint_types.ty) list) (t : Quint_types.ty) =
  let go = resolve_deep types in
  match t with
  | Quint_types.TConst name -> (
      match type_body types name with Some body -> go body | None -> t)
  | Quint_types.TSet e -> Quint_types.TSet (go e)
  | Quint_types.TList e -> Quint_types.TList (go e)
  | Quint_types.TFun (a, b) -> Quint_types.TFun (go a, go b)
  | Quint_types.TOper (args, r) -> Quint_types.TOper (List.map go args, go r)
  | Quint_types.TRecord fs -> Quint_types.TRecord (List.map (fun (n, t) -> (n, go t)) fs)
  | Quint_types.TSum fs -> Quint_types.TSum (List.map (fun (n, t) -> (n, go t)) fs)
  | t -> t

(* ---- opcode spellings --------------------------------------------------- *)

(* The alias pairs, one row per legacy spelling and its canonical form. The
   table is the single derivation home: the operator function and the
   alias-spelling cell both read it. *)
let aliases =
  [ ("add", "iadd"); ("sub", "isub"); ("mul", "imul"); ("ineg", "iuminus");
    ("neg", "iuminus"); ("lt", "ilt"); ("le", "ilte"); ("gt", "igt");
    ("ge", "igte"); ("inM", "in") ]

(* The operator a spelling denotes. The decoder carries both the i-forms and
   the legacy spellings, and both components reason on one operator. *)
let canonical op = match List.assoc_opt op aliases with Some c -> c | None -> op

(* The opcode families both components classify by result type. One home, so
   the two read the same membership (the shared-fact check).
   `length` is an integer and `oneOf` carries its element's type, so neither
   belongs to the boolean family. *)
let int_ops = [ "iadd"; "isub"; "imul"; "iuminus" ]

let cmp_ops = [ "ilt"; "ilte"; "igt"; "igte" ]

let bool_ops = cmp_ops @ [ "contains"; "in"; "subseteq" ]
