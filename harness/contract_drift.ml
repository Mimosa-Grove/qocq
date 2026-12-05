(* The contract copy drift check. Licence: AGPL-3.0-or-later.
   Why: the contract copy's revision pin must re-derive and match the reference. *)

module H = Hutil

let marker = "Revision pin: sha256 `"

let hex_byte b = (b >= 48 && b <= 57) || (b >= 97 && b <= 102)

let digest_of path = H.sub (Hdigest.sha256_file path) 0 64

let pin_of file =
  let text = H.read_file file in
  let i =
    match H.find_opt marker text with
    | Some i -> i
    | None -> raise (Failure (file ^ ": no revision pin line"))
  in
  let start = i + String.length marker in
  let stated = H.sub text start (start + 64) in
  String.iter
    (fun c ->
      if not (hex_byte (Char.code c)) then
        raise (Failure (file ^ ": pin is not 64 hex digits")))
    stated;
  let pinned = H.sub text 0 start ^ "PIN" ^ H.sub_from text (start + 64) in
  let tmp = "/tmp/qocq-contract-drift-" ^ Hosts.unique () in
  H.write_file tmp pinned;
  let recomputed = digest_of tmp in
  Hosts.rm tmp;
  (stated, recomputed)

let check_copy copy_file contract_file =
  let copy_stated, copy_recomputed = pin_of copy_file in
  Printf.printf "CONTRACT-DRIFT copy=%s stated=%s recomputed=%s\n" copy_file
    copy_stated copy_recomputed;
  if copy_stated <> copy_recomputed then begin
    Printf.printf
      "CONTRACT-DRIFT FAIL %s: the copy's pin does not re-derive\n"
      copy_file;
    false
  end
  else if not (Hosts.exists contract_file) then begin
    Printf.printf
      "CONTRACT-DRIFT FAIL %s: the contract reference is absent, so the copy \
       cannot be compared\n"
      contract_file;
    false
  end
  else begin
    let contract_stated, contract_recomputed = pin_of contract_file in
    Printf.printf "CONTRACT-DRIFT contract=%s stated=%s recomputed=%s\n"
      contract_file contract_stated contract_recomputed;
    if contract_stated <> contract_recomputed then begin
      Printf.printf
        "CONTRACT-DRIFT FAIL %s: the contract's pin does not re-derive\n"
        contract_file;
      false
    end
    else if copy_stated <> contract_stated then begin
      Printf.printf
        "CONTRACT-DRIFT FAIL %s states %s but the contract states %s\n"
        copy_file copy_stated contract_stated;
      false
    end
    else begin
      Printf.printf "CONTRACT-DRIFT copies=%s contract=%s in step\n"
        copy_file contract_file;
      true
    end
  end

let self_test_cell contract =
  let text = H.read_file contract in
  let stale = "/tmp/qocq-contract-stale-" ^ Hosts.unique () in
  H.write_file stale
    (text ^ "\n" ^ "A line the contract does not carry." ^ "\n");
  let refused = not (check_copy stale contract) in
  Hosts.rm stale;
  Printf.printf "CONTRACT-DRIFT SELF-TEST stale copy refused=%s\n"
    (if refused then "yes" else "no");
  refused

let run args =
  let self_test = List.exists (fun a -> a = "--self-test") args in
  let positional =
    List.filter (fun a -> not (H.has_prefix "--" a)) args
  in
  let copy_path =
    match positional with
    | p :: _ -> p
    | [] -> (
        match Sys.getenv_opt "QOCQ_CONTRACT" with
        | Some p -> p
        | None -> raise (Failure "QOCQ_CONTRACT is not set"))
  in
  let contract_path =
    match Sys.getenv_opt "QOCQ_CONTRACT_REF" with
    | Some p -> p
    | None -> raise (Failure "QOCQ_CONTRACT_REF is not set")
  in
  let copy_ok = check_copy copy_path contract_path in
  let test_ok = if self_test then self_test_cell contract_path else true in
  if copy_ok && test_ok then begin
    print_string "RESULT: pass\n";
    print_string "END-MARKER-CONTRACT-DRIFT pass\n";
    0
  end
  else begin
    print_string "RESULT: fail\n";
    print_string "END-MARKER-CONTRACT-DRIFT fail\n";
    1
  end
