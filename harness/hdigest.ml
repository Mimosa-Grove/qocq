(* Harness digest layer. Licence: AGPL-3.0-or-later.
   Why: the ports derive file digests in-process (SHA-256) and git blob ids
   (SHA-1), with no external sha256sum or git call at run time. *)

let read_file = Hutil.read_file

let sha256_hex s = Sha256.digest_bytes s
let sha256_file path = Sha256.digest_bytes (read_file path)
let sha1_hex s = Sha1.digest_bytes s
let git_blob_hex s = Sha1.blob_digest s
let git_blob_file path = Sha1.blob_digest (read_file path)
