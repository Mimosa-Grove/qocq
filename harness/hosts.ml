(* Host process and file helpers for the instruments.
   Licence: AGPL-3.0-or-later.
   Why: the instruments run subprocesses through a shell runner and a captured
   variant and touch the filesystem directly, so those calls live here: /bin/sh
   for shell strings, captured stdout with stderr forwarded, sorted directory
   listings and existence checks that never throw. *)

module H = Hutil

let clock = Unix.gettimeofday

let pid = Unix.getpid ()

let counter = ref 0

(* a suffix unique within this process and across concurrent processes *)
let unique () =
  incr counter;
  Printf.sprintf "%d-%d-%.0f" pid !counter (clock () *. 1000000.)

let run_capture prog args =
  let so = Filename.temp_file "qocq-host" ".out" in
  let se = Filename.temp_file "qocq-host" ".err" in
  let fdo =
    Unix.openfile so [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
  in
  let fde =
    Unix.openfile se [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
  in
  let pid' =
    Unix.create_process prog (Array.of_list (prog :: args)) Unix.stdin fdo fde
  in
  Unix.close fdo;
  Unix.close fde;
  let _, st = Unix.waitpid [] pid' in
  let out = H.read_file so and err = H.read_file se in
  (try Sys.remove so with _ -> ());
  (try Sys.remove se with _ -> ());
  let code =
    match st with
    | Unix.WEXITED c -> c
    | Unix.WSIGNALED s -> 128 + s
    | Unix.WSTOPPED _ -> 0
  in
  (out, err, code)

(* sh: run a shell string, streams inherited, return the exit code *)
let sh cmd =
  flush stdout;
  let pid' =
    Unix.create_process "/bin/sh"
      [| "/bin/sh"; "-c"; cmd |]
      Unix.stdin Unix.stdout Unix.stderr
  in
  let _, st = Unix.waitpid [] pid' in
  flush stdout;
  match st with
  | Unix.WEXITED c -> c
  | Unix.WSIGNALED s -> 128 + s
  | Unix.WSTOPPED _ -> 0

(* sh-capture: trimmed stdout, stderr forwarded, exit code dropped *)
let sh_capture cmd =
  let out, err, _ = run_capture "/bin/sh" [ "-c"; cmd ] in
  if err <> "" then output_string stderr err;
  flush stderr;
  H.trim out

let sh_capture_all cmd =
  let out, err, code = run_capture "/bin/sh" [ "-c"; cmd ] in
  (out, err, code)

let read_file = H.read_file
let write_file = H.write_file

let exists path = try Sys.file_exists path with _ -> false

let is_dir path = try Sys.is_directory path with _ -> false

let dir path = try Array.to_list (Sys.readdir path) with _ -> []

let dir_sorted path = List.sort String.compare (dir path)

let mkdir path = try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()

let rmdir path = try Unix.rmdir path with _ -> ()

let rm path = try Sys.remove path with _ -> ()

let rec rm_rf path =
  if is_dir path then begin
    List.iter (fun e -> rm_rf (Filename.concat path e)) (dir path);
    rmdir path
  end
  else rm path

(* relative paths of files under root, sorted; dot entries skipped *)
let rec walk_files root =
  let out = ref [] in
  let rec go d rel =
    List.iter
      (fun e ->
        if e <> "." && e <> ".." then begin
          let p = Filename.concat d e in
          if is_dir p then go p (rel ^ e ^ "/")
          else out := (rel ^ e) :: !out
        end)
      (dir_sorted d)
  in
  go root "";
  List.sort String.compare !out

let ocaml_string_of_repr s = s
