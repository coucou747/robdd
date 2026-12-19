let with_pt ?(native_unfolder=Script_path.worker ()) ?(factor_reads=false)
    ?(empty_places=[]) ?(dead_events=[]) path properties (config:Config.t) fn =
 let exam=config.exam in
 let temp=Filename.temp_file ?temp_dir:(Sys.getenv_opt "MCC_IMPORT_TMP") "mcc-import" "" in
 Sys.remove temp;Unix.mkdir temp 0o700;
 let cleanup()=Array.iter(fun p->Sys.remove(Filename.concat temp p))(Sys.readdir temp);Unix.rmdir temp in
 Fun.protect ~finally:cleanup (fun()->
  let output=Filename.concat temp "conversion.json" in
  let fd=Unix.openfile output [Unix.O_CREAT;Unix.O_WRONLY] 0o600 in
  let native=[native_unfolder;string_of_int(Config.memory_bytes config.memory);string_of_float config.timeout;
    string_of_int config.workers] @ (if factor_reads then ["factor-reads"] else [])
    @ List.map(fun id->"empty-place="^id)empty_places
    @ List.map(fun id->"dead-event="^id)dead_events in
  let args=Array.of_list(["python3";(Script_path.resolve "mcc_import.py");path;Option.value ~default:"-" properties;exam;temp] @ native) in
  let pid=Unix.create_process "python3" args Unix.stdin fd Unix.stderr in
  Unix.close fd;let _,status=Unix.waitpid [] pid in
  (match status with
   | Unix.WSIGNALED signal | Unix.WSTOPPED signal ->
     Status.fail Internal_error ("colored import interrupted by signal "^string_of_int signal)
   | Unix.WEXITED _ -> ());
  let json=Yojson.Safe.from_file output in
  let open Yojson.Safe.Util in
  match status,member "status" json with
  | Unix.WEXITED 0,`String "SOLVED" ->
    let model=member "model" json |> to_string in
    let properties=match member "properties" json with `String p->Some p | _->None in
    let generic_formula=match member "generic_exam" json with
      | `Null->None
      | `String name when name=exam && List.mem name ["OneSafe";"StableMarking";"QuasiLiveness";"Liveness"] ->
        let path=match properties with Some p->p | None->Status.fail Invalid_input "missing generated generic property" in
        (match Property.load path with
         | [property] when property.Property.id=exam->Some property.formula
         | _->Status.fail Invalid_input "invalid generated generic property")
      | _->Status.fail Invalid_input "generated generic exam mismatch" in
    let result=fn model properties generic_formula in
    (match result with `Assoc fields->`Assoc(("conversion",member "conversion" json)::fields) | _->result)
  | _,`String "UNSUPPORTED"->Status.fail Unsupported (member "message" json |> to_string)
  | _,`String "OUT_OF_MEMORY"->Status.fail Out_of_memory (member "message" json |> to_string)
  | _,`String "TIMEOUT"->Status.fail Timeout (member "message" json |> to_string)
  | _->Status.fail Invalid_input (Yojson.Safe.to_string json))
