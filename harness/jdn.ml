(* A small reader for the pin manifests. Licence: AGPL-3.0-or-later.
   Why: instruments.jdn and spec-set.jdn use Janet data notation (JDN). The
   instruments must read the same fields without a runtime, so this reader
   covers the literal subset those files use: tables, tuples, arrays, keywords,
   strings, integers and booleans. *)

type t =
  | Str of string
  | Num of float
  | Bool of bool
  | Nil
  | Kw of string
  | Sym of string
  | Arr of t list
  | Tab of (string * t) list

exception Parse_error of string

let parse_string s =
  let n = String.length s in
  let i = ref 0 in
  let peek () = if !i < n then Some s.[!i] else None in
  let skip_ws () =
    let go = ref true in
    while !go do
      match peek () with
      | Some (' ' | '\t' | '\n' | '\r') -> incr i
      | Some '#' ->
          while !i < n && s.[!i] <> '\n' do
            incr i
          done
      | _ -> go := false
    done
  in
  let rec value () =
    skip_ws ();
    match peek () with
    | Some '[' ->
        incr i;
        let xs = seq ']' in
        Arr xs
    | Some '@' when !i + 1 < n && s.[!i + 1] = '[' ->
        i := !i + 2;
        Arr (seq ']')
    | Some '{' ->
        incr i;
        let xs = seq '}' in
        let rec pairs acc = function
          | k :: v :: rest ->
              let key =
                match k with
                | Kw k -> k
                | Str k -> k
                | Sym k -> k
                | _ -> raise (Parse_error "table key is not a keyword")
              in
              pairs ((key, v) :: acc) rest
          | [] -> List.rev acc
          | _ -> raise (Parse_error "odd table element count")
        in
        Tab (pairs [] xs)
    | Some '"' -> Str (string_lit ())
    | Some ':' -> Kw (token (fun c -> not (whitespace c) && not (delim c)) 1)
    | Some c when digit c || c = '-' || c = '+' -> Num (number ())
    | Some _ ->
        let t = token (fun c -> not (whitespace c) && not (delim c)) 0 in
        (match t with
        | "true" -> Bool true
        | "false" -> Bool false
        | "nil" -> Nil
        | _ -> Sym t)
    | None -> raise (Parse_error "unexpected end of input")
  and whitespace = function
    | ' ' | '\t' | '\n' | '\r' | ',' -> true
    | _ -> false
  and delim = function
    | '[' | ']' | '{' | '}' | '(' | ')' | '"' -> true
    | _ -> false
  and digit c = c >= '0' && c <= '9'
  and seq close =
    let out = ref [] in
    let go = ref true in
    while !go do
      skip_ws ();
      match peek () with
      | Some c when c = close ->
          incr i;
          go := false
      | None -> raise (Parse_error "unclosed collection")
      | _ -> out := value () :: !out
    done;
    List.rev !out
  and token pred skip =
    i := !i + skip;
    let start = !i in
    while !i < n && pred s.[!i] do
      incr i
    done;
    String.sub s start (!i - start)
  and number () =
    let start = !i in
    (if !i < n && (s.[!i] = '-' || s.[!i] = '+') then incr i);
    while !i < n && (digit s.[!i] || s.[!i] = '.' || s.[!i] = 'e' || s.[!i] = 'E' || s.[!i] = '-') do
      incr i
    done;
    try float_of_string (String.sub s start (!i - start))
    with _ -> raise (Parse_error "bad number")
  and string_lit () =
    incr i;
    let b = Buffer.create 16 in
    let go = ref true in
    while !go do
      if !i >= n then raise (Parse_error "unclosed string")
      else
        match s.[!i] with
        | '"' ->
            incr i;
            go := false
        | '\\' ->
            incr i;
            if !i < n then begin
              (match s.[!i] with
              | 'n' -> Buffer.add_char b '\n'
              | 't' -> Buffer.add_char b '\t'
              | 'r' -> Buffer.add_char b '\r'
              | '\\' -> Buffer.add_char b '\\'
              | '"' -> Buffer.add_char b '"'
              | '0' -> Buffer.add_char b '\000'
              | c -> Buffer.add_char b c);
              incr i
            end
        | c ->
            Buffer.add_char b c;
            incr i
    done;
    Buffer.contents b
  in
  let v = value () in
  skip_ws ();
  v

let parse_file path = parse_string (Hutil.read_file path)

let field t key =
  match t with
  | Tab kvs -> List.assoc_opt key kvs
  | _ -> None

let get_str t key =
  match field t key with Some (Str s) -> s | Some (Sym s) -> s | _ -> ""

let get_list t key =
  match field t key with Some (Arr xs) -> xs | _ -> []

let as_list = function Arr xs -> xs | _ -> []
