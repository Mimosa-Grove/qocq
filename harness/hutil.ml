(* Harness string helpers. Licence: AGPL-3.0-or-later.
   Why: the instruments' output must match the reference semantics exactly, so
   these helpers implement split, trim and find with the same rules
   (separator first, empty parts kept, one whitespace set). *)

let whitespace = " \t\n\r\011\012"

let mem_char c set = String.contains set c

let trim_chars s set =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && mem_char s.[!i] set do
    incr i
  done;
  let j = ref (n - 1) in
  while !j >= !i && mem_char s.[!j] set do
    decr j
  done;
  if !j < !i then "" else String.sub s !i (!j - !i + 1)

(* string/trim: leading and trailing whitespace. *)
let trim s = trim_chars s whitespace

(* string/split: separator first, every part kept (empties included). *)
let split sep s =
  let sl = String.length sep and n = String.length s in
  if sl = 0 then [ s ]
  else begin
    let out = ref [] and start = ref 0 and i = ref 0 in
    while !i + sl <= n do
      if String.sub s !i sl = sep then begin
        out := String.sub s !start (!i - !start) :: !out;
        i := !i + sl;
        start := !i
      end
      else incr i
    done;
    out := String.sub s !start (n - !start) :: !out;
    List.rev !out
  end

(* string/find: pattern first, 0-based index or None. *)
let find_from pat s start =
  let pl = String.length pat and n = String.length s in
  if pl = 0 then Some start
  else begin
    let i = ref start and found = ref None in
    while !found = None && !i + pl <= n do
      if String.sub s !i pl = pat then found := Some !i else incr i
    done;
    !found
  end

let find_opt pat s = find_from pat s 0

let contains pat s = find_opt pat s <> None

(* string/has-prefix? and string/has-suffix?: pattern first. *)
let has_prefix pat s =
  let pl = String.length pat in
  String.length s >= pl && String.sub s 0 pl = pat

let has_suffix pat s =
  let pl = String.length pat and n = String.length s in
  n >= pl && String.sub s (n - pl) pl = pat

let join xs sep = String.concat sep xs

let sub_from s start =
  let n = String.length s in
  if start >= n then "" else String.sub s start (n - start)

let sub s start stop =
  let n = String.length s in
  let start = max 0 start and stop = min n stop in
  if stop <= start then "" else String.sub s start (stop - start)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write_file path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content)

let string_of_bool = string_of_bool

(* starts-kw?: has-prefix and the next byte is a space (or end). *)
let starts_kw line kw =
  has_prefix kw line
  &&
  let k = String.length kw in
  k = String.length line || (String.length line > k && line.[k] = ' ')
