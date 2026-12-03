(* Qocq string-literal value set: the one derivation classification and
   emission share. Licence: AGPL-3.0-or-later.
   Why: the closed-literal rule of section 5.2 case 7 admits a
   str type position on the module's value set, and emission keys its StrLit
   enumeration on the same set, so the two must read the same nodes.
   See sections 5.2 and 5.6. *)

(* A string literal carries interpolation when its text holds the form the
   decoder leaves in the literal (the parse IR has no node for it). *)
let has_interpolation value =
  let n = String.length value in
  let rec go i = i + 1 < n && ((value.[i] = '$' && value.[i + 1] = '{') || go (i + 1)) in
  n >= 2 && go 0

(* The literals a body denotes as values. A record field label, a `with` field
   label and a field-access name are string nodes in the parse IR and none of
   them is a value, so the walk skips the label and follows the operand or the
   value beside it. *)
let rec literals_in (e : Ir.expr) : string list =
  match e with
  | Ir.Str { value; _ } -> [ value ]
  | Ir.App { opcode = Ir.Other "variant"; args = _constructor :: rest; _ } ->
      List.concat_map literals_in rest
  | Ir.App { opcode = Ir.Other "Rec"; args; _ } ->
      let rec values acc = function
        | Ir.Str _ :: v :: rest -> values (v :: acc) rest
        | _ -> List.rev acc
      in
      List.concat_map literals_in (values [] args)
  | Ir.App { opcode = Ir.Other "field"; args = operand :: _; _ } -> literals_in operand
  | Ir.App { opcode = Ir.Other "with"; args = operand :: Ir.Str _ :: rest; _ } ->
      literals_in operand @ List.concat_map literals_in rest
  | Ir.App { args; _ } -> List.concat_map literals_in args
  | Ir.Lambda { body; _ } -> literals_in body
  | Ir.Let { binder_body; body; _ } -> literals_in binder_body @ literals_in body
  | _ -> []

(* The module's closed-literal fact: at least one declaration body denotes a
   fixed string value. An interpolated literal is not fixed, so it does not
   carry the fact. *)
let closed_present decls =
  List.exists
    (fun (d : Ir.declaration) ->
      match d.Ir.body with
      | None -> false
      | Some b -> List.exists (fun v -> not (has_interpolation v)) (literals_in b))
    decls
