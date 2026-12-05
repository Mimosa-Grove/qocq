(** SHA-1, FIPS 180-1.

    Used for the git blob hashes the harness derives, matching git's object
    identifiers. Stdlib only: no crypto library is a production dependency.
    Licence: AGPLv3 - see LICENSE. *)

let block h block =
  let w = Array.make 80 0l in
  let rotl x n =
    Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))
  in
  for i = 0 to 15 do
    let b = i * 4 in
    w.(i) <-
      Int32.logor
        (Int32.shift_left (Int32.of_int (Char.code block.[b])) 24)
        (Int32.logor
           (Int32.shift_left (Int32.of_int (Char.code block.[b + 1])) 16)
           (Int32.logor
              (Int32.shift_left (Int32.of_int (Char.code block.[b + 2])) 8)
              (Int32.of_int (Char.code block.[b + 3]))))
  done;
  for i = 16 to 79 do
    let x =
      Int32.logxor (Int32.logxor w.(i - 3) w.(i - 8))
        (Int32.logxor w.(i - 14) w.(i - 16))
    in
    w.(i) <- rotl x 1
  done;
  let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
  let d = ref h.(3) and e = ref h.(4) in
  for i = 0 to 79 do
    let f, k =
      if i < 20 then
        (Int32.logor (Int32.logand !b !c) (Int32.logand (Int32.lognot !b) !d), 0x5a827999l)
      else if i < 40 then
        (Int32.logxor (Int32.logxor !b !c) !d, 0x6ed9eba1l)
      else if i < 60 then
        ( Int32.logor
            (Int32.logor (Int32.logand !b !c) (Int32.logand !b !d))
            (Int32.logand !c !d),
          0x8f1bbcdcl )
      else (Int32.logxor (Int32.logxor !b !c) !d, 0xca62c1d6l)
    in
    let temp =
      Int32.add
        (Int32.add (Int32.add (rotl !a 5) f) (Int32.add !e k))
        w.(i)
    in
    e := !d;
    d := !c;
    c := rotl !b 30;
    b := !a;
    a := temp
  done;
  h.(0) <- Int32.add h.(0) !a;
  h.(1) <- Int32.add h.(1) !b;
  h.(2) <- Int32.add h.(2) !c;
  h.(3) <- Int32.add h.(3) !d;
  h.(4) <- Int32.add h.(4) !e

let digest_bytes s =
  let len = String.length s in
  let h = [| 0x67452301l; 0xefcdab89l; 0x98badcfel; 0x10325476l; 0xc3d2e1f0l |] in
  let full = len / 64 in
  for i = 0 to full - 1 do
    block h (String.sub s (i * 64) 64)
  done;
  let rest = len - (full * 64) in
  let tail = Bytes.make 128 '\000' in
  Bytes.blit_string s (full * 64) tail 0 rest;
  Bytes.set tail rest '\x80';
  let tail_len = if rest < 56 then 64 else 128 in
  let bits = Int64.mul (Int64.of_int len) 8L in
  for i = 0 to 7 do
    let shift = 56 - (i * 8) in
    Bytes.set tail (tail_len - 8 + i)
      (Char.chr
         (Int64.to_int (Int64.logand (Int64.shift_right_logical bits shift) 0xffL)))
  done;
  for i = 0 to (tail_len / 64) - 1 do
    block h (Bytes.sub_string tail (i * 64) 64)
  done;
  let buf = Buffer.create 40 in
  Array.iter (fun x -> Buffer.add_string buf (Printf.sprintf "%08lx" x)) h;
  Buffer.contents buf

(* A git blob object id: sha1 of "blob <length>\\0" ^ bytes. *)
let blob_digest s =
  digest_bytes (Printf.sprintf "blob %d\000%s" (String.length s) s)
