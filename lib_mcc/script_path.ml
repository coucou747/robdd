let absolute path =
  if Filename.is_relative path then Filename.concat (Sys.getcwd()) path else path

let resource_root () =
  Filename.dirname (Filename.dirname (absolute Sys.executable_name))

let resolve name =
  let directory=match Sys.getenv_opt "MCC_SCRIPT_DIR" with
    | Some directory->absolute directory
    | None->Filename.concat (resource_root ()) "scripts" in
  Filename.concat directory name

let worker () = Filename.concat (resource_root ()) "bin/mcc.exe"
