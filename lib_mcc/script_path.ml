let absolute path =
  if Filename.is_relative path then Filename.concat (Sys.getcwd()) path else path

let resource_root () =
  Filename.dirname (Filename.dirname (absolute Sys.executable_name))

let resolve name =
  let directory=match Sys.getenv_opt "MCC_SCRIPT_DIR" with
    | Some directory->absolute directory
    | None->Filename.concat (resource_root ()) "scripts" in
  let path=Filename.concat directory name in
  if not(Sys.file_exists path) then
    Status.fail Internal_error ("MCC helper script not found: "^path);
  path

let worker () = match Sys.getenv_opt "MCC_NATIVE_WORKER" with
  | Some path -> absolute path
  | None -> Filename.concat (resource_root ()) "bin/mcc.exe"
