(* Digest-layer proof: the SHA-1 git blob hashes match git hash-object.
   Licence: AGPL-3.0-or-later.
   Why: the vendored SHA-1 must agree with git's object ids on the pinned
   artefacts the harness preserves. Six git-tracked pins are hashed here. *)

module H = Hutil

(* the six pinned artefacts: the three census-family instruments, the two
   manifests and the suite driver the slice preserves byte-for-byte *)
let pins =
  [ "harness/census.ml";
    "harness/term_census.ml";
    "harness/node_classes.ml";
    "instruments.jdn";
    "spec-set.jdn";
    "run_tests.sh" ]

let git_capture args =
  let try_prog prog =
    try Some (Hosts.run_capture prog args) with _ -> None
  in
  match try_prog "/usr/bin/git" with
  | Some r -> r
  | None -> (
      match try_prog "git" with
      | Some r -> r
      | None -> ("", "", 127))

let run _args =
  let ok = ref true in
  List.iter
    (fun p ->
      let ours = Hdigest.git_blob_file p in
      let out, _, _ = git_capture [ "hash-object"; p ] in
      let theirs = H.trim out in
      if ours = theirs then Printf.printf "GIT-BLOB %s sha1=%s ok\n" p ours
      else begin
        Printf.printf "GIT-BLOB %s ours=%s git=%s FAIL\n" p ours theirs;
        ok := false
      end)
    pins;
  print_string (if !ok then "RESULT: pass\n" else "RESULT: fail\n");
  print_string "END-MARKER-GIT-BLOBS\n";
  if !ok then 0 else 1
