(** Acquisition and indexing use the same safe, digest-checked implementation as the CLI. *)
let command args =
 let argv=Array.of_list("python3"::(Script_path.resolve "mcc_data.py")::args) in
 let pid=Unix.create_process "python3" argv Unix.stdin Unix.stdout Unix.stderr in
 match snd(Unix.waitpid [] pid) with
 | Unix.WEXITED 0->()
 | _->Status.fail Invalid_input "MCC acquisition/indexing failed; see acquisition diagnostics"
let fetch ?(edition=2026) ?(max_bytes=Int64.mul 60L (Int64.shift_left 1L 30)) ?(max_files=500000) () =
 command["fetch";"--edition";string_of_int edition;"--max-bytes";Int64.to_string max_bytes;"--max-files";string_of_int max_files]
