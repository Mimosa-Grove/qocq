(* Qocq type trees from quint's parse JSON. Licence: AGPL-3.0-or-later.
   Why: the vendored audit decoder keeps declaration annotations but not the
   type bodies of `type` declarations, and emission needs those bodies.
   See vendor/PROVENANCE.md. *)

type ty =
  | TInt
  | TBool
  | TStr
  | TConst of string
  | TSet of ty
  | TList of ty
  | TFun of ty * ty
  | TOper of ty list * ty
  | TRecord of (string * ty) list
  | TSum of (string * ty) list
  | TEmpty
  | TUnknown of string

let field name = function
  | `Assoc fs -> List.assoc_opt name fs
  | _ -> None

let as_list = function `List xs -> xs | _ -> []

let rec of_json (json : Yojson.Safe.t) : ty =
  match field "kind" json with
  | Some (`String "int") -> TInt
  | Some (`String "bool") -> TBool
  | Some (`String "str") -> TStr
  | Some (`String "empty") -> TEmpty
  | Some (`String "const") -> (
      match field "name" json with
      | Some (`String name) -> TConst name
      | _ -> TUnknown "const")
  | Some (`String "set") -> (
      match field "elem" json with Some e -> TSet (of_json e) | None -> TUnknown "set")
  | Some (`String "list") -> (
      match field "elem" json with Some e -> TList (of_json e) | None -> TUnknown "list")
  | Some (`String "fun") -> (
      match (field "arg" json, field "res" json) with
      | Some a, Some r -> TFun (of_json a, of_json r)
      | _ -> TUnknown "fun")
  | Some (`String "oper") -> (
      let args = match field "args" json with Some (`List xs) -> List.map of_json xs | _ -> [] in
      match field "res" json with Some r -> TOper (args, of_json r) | None -> TUnknown "oper")
  | Some (`String "rec") -> (
      match field "fields" json with Some f -> TRecord (row f) | None -> TUnknown "rec")
  | Some (`String "sum") -> (
      match field "fields" json with Some f -> TSum (row f) | None -> TUnknown "sum")
  | Some (`String "tup") -> (
      match field "fields" json with Some f -> TSum (row f) | None -> TUnknown "tup")
  | Some (`String k) -> TUnknown k
  | Some _ -> TUnknown "?"
  | None -> TUnknown "?"

and row json : (string * ty) list =
  as_list (match field "fields" json with Some (`List xs) -> `List xs | _ -> `List [])
  |> List.filter_map (fun item ->
         match (field "fieldName" item, field "fieldType" item) with
         | Some (`String name), Some t -> Some (name, of_json t)
         | _ -> None)

(* Every `type NAME = ...` declaration in the program, in source order. *)
let typedefs (json : Yojson.Safe.t) : (string * ty) list =
  let modules = match field "modules" json with Some (`List xs) -> xs | _ -> [] in
  List.concat_map
    (fun m ->
      let decls = match field "declarations" m with Some (`List xs) -> xs | _ -> [] in
      List.filter_map
        (fun d ->
          match (field "kind" d, field "name" d, field "type" d) with
          | Some (`String "typedef"), Some (`String name), Some t ->
              Some (name, of_json t)
          | _ -> None)
        decls)
    modules
