(** Run an isolated fresh worker and return its complete resource/status record.
    The campaign driver additionally requires a delegated memory cgroup. *)
let run ~executable args =
 let output=Filename.temp_file "mcc-supervised" ".json" in
 Fun.protect ~finally:(fun()->Sys.remove output) (fun()->
  let fd=Unix.openfile output [Unix.O_WRONLY;Unix.O_TRUNC] 0o600 in
  let argv=Array.of_list("python3"::(Script_path.resolve "mcc_run.py")::"--executable"::executable::"--"::args) in
  let pid=Unix.create_process "python3" argv Unix.stdin fd Unix.stderr in
  Unix.close fd;ignore(Unix.waitpid [] pid);
  try Yojson.Safe.from_file output with Yojson.Json_error _->Status.fail Internal_error "supervisor returned no complete JSON result")
