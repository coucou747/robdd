type failure = Time | Memory | Variable_limit of string | Unsupported of string | Error of string

let with_directory run =
  let directory=Filename.temp_file ?temp_dir:(Sys.getenv_opt "MCC_IMPORT_TMP") "mcc-ltl-attempt-" "" in
  Sys.remove directory;
  Unix.mkdir directory 0o700;
  let rec remove path =
    match (Unix.lstat path).Unix.st_kind with
    | Unix.S_DIR->
      Array.iter(fun name->remove (Filename.concat path name))(Sys.readdir path);
      Unix.rmdir path
    | _->Unix.unlink path
    | exception Unix.Unix_error(Unix.ENOENT,_,_)->() in
  let rec cleanup retries =
    try remove directory with Unix.Unix_error(Unix.ENOTEMPTY,_,_) when retries>0->
      Unix.sleepf 0.02;cleanup (retries-1) in
  Fun.protect ~finally:(fun()->cleanup 3)(fun()->run directory)

let supervise ~check ~deadline ~memory ~directory ?(on_progress=ignore) command =
  let env=Unix.environment () |> Array.to_list
    |> List.filter(fun binding->not(String.starts_with ~prefix:"MCC_RUN_DIR=" binding))
    |> fun bindings->Array.of_list(("MCC_RUN_DIR="^directory)::bindings) in
  let path name=Filename.concat directory name in
  let with_fd file flags use =
    let fd=Unix.openfile file (Unix.O_CLOEXEC::flags) 0o600 in
    Fun.protect ~finally:(fun()->Unix.close fd)(fun()->use fd) in
  let args=Array.of_list(["setsid";"--";"prlimit";"--as="^string_of_int(memory/10*9);"--"]@command) in
  let pid=with_fd "/dev/null" [Unix.O_RDONLY] (fun stdin->
    with_fd (path "stdout") [Unix.O_WRONLY;Unix.O_CREAT;Unix.O_TRUNC] (fun stdout->
      with_fd (path "stderr") [Unix.O_WRONLY;Unix.O_CREAT;Unix.O_TRUNC] (fun stderr->
        Unix.create_process_env "setsid" args env stdin stdout stderr))) in
  let rec wait flags =
    try Unix.waitpid flags pid with Unix.Unix_error(Unix.EINTR,_,_)->wait flags in
  let reaped=ref false in
  let kill target =
    try Unix.kill target Sys.sigkill with Unix.Unix_error(Unix.ESRCH,_,_)->() in
  let used=Property_schedule.memory_reader () in
  let next_progress=ref 0. in
  Fun.protect ~finally:(fun()->
    kill (-pid);
    if not !reaped then begin kill pid;ignore(wait []) end)(fun()->
    let rec poll () =
      match wait [Unix.WNOHANG] with
      | 0,_->
        let now=Unix.gettimeofday() in
        if now>=deadline then Result.Error Time
        else begin
          check();
          if now>= !next_progress then begin
            next_progress:=now+.0.25;
            on_progress ()
          end;
          if used ()>=memory/10*9 then Result.Error Memory
          else (Unix.sleepf 0.02;poll())
        end
      | _,status->reaped:=true;Ok status in
    poll ())

let schedule ~check ~deadline ~generation ~pending ~attempt =
  let blocked=Hashtbl.create 16 in
  let rec sweep round =
    check();
    let current=generation () in
    let waiting=pending () in
    let runnable=List.filter(fun id->
      match Hashtbl.find_opt blocked id with Some (g,_) when g=current->false | _->true)waiting in
    if waiting=[] then []
    else if Unix.gettimeofday()>=deadline then List.map(fun id->id,Time)waiting
    else if runnable=[] then List.map(fun id->id,snd(Hashtbl.find blocked id))waiting
    else begin
      let cap=match round with
        | 1->10. | 2->30. | 3->90.
        | n->90. *. (2. ** float_of_int (min 8 (n-3))) in
      List.iteri(fun i id->
        let now=Unix.gettimeofday() in
        if now<deadline && List.mem id (pending ()) then begin
          let slice=min cap ((deadline-.now)/.float_of_int (List.length runnable-i)) in
          let version=generation () in
          match attempt ~round ~generation:version ~until:(now+.slice) id with
          | None->Hashtbl.remove blocked id
          | Some Time->()
          | Some failure->Hashtbl.replace blocked id (version,failure)
        end)runnable;
      sweep (round+1)
    end in
  sweep 1
