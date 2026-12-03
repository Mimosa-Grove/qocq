(* Qocq: the Quint to Rocq bridge. Licence: AGPL-3.0-or-later.
   Why: one Quint specification gains a kernel-checked assurance rung.
   See the acceptance contract for the subset and the refusal table. *)

let version = "0.1.0"

(* The fifteen ranked entry codes of section 5.5, in rank
   order. *)
let entry_codes =
  [ "R-TEMPORAL";
    "R-MODULE";
    "R-NO-MACHINE";
    "R-PARAM";
    "R-CONST";
    "R-ASSUME";
    "R-TYPE-LIST";
    "R-EXPR-UNIVERSE";
    "R-EXPR-COLLECTION";
    "R-EXPR-RANGE";
    "R-EXPR-ARITH";
    "R-TYPE-SET-ELEM";
    "R-TYPE-STR-OPEN";
    "R-CONSTRUCT";
    "R-COMPANION-MISSING" ]

(* The unranked construct codes, in the report's order. *)
let construct_codes = [ "R-RUN"; "R-VAL-SET"; "R-VAL-UNSELECTED" ]

(* The gate codes. They never compete with an entry code in one cell. *)
let gate_codes = [ "EMIT-UNKNOWN-PROPERTY"; "PIN-STATEMENT-MOVED"; "PIN-MISSING" ]

let refusal_codes = entry_codes @ construct_codes @ gate_codes

let rank code =
  let rec go i = function
    | [] -> None
    | c :: rest -> if c = code then Some i else go (i + 1) rest
  in
  go 1 entry_codes

(* The higher-ranked of two entry codes; None loses to Some. *)
let better left right =
  match (left, right) with
  | None, x -> x
  | x, None -> x
  | Some a, Some b -> (
      match (rank a, rank b) with
      | Some ra, Some rb -> if ra <= rb then Some a else Some b
      | _ -> Some a)
