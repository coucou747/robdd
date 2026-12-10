type failure = Time | Memory
exception Slice of failure

let memory_reader () =
  let cgroup=try In_channel.with_open_text "/proc/self/cgroup" (fun input->
    In_channel.input_lines input |> List.find_map(fun line->
      if String.starts_with ~prefix:"0::/" line && String.length line>4 then
        Some("/sys/fs/cgroup"^String.sub line 3 (String.length line-3)^"/memory.current")
      else None))
    with Sys_error _->None in
  let cgroup_bytes () =
    match cgroup with None->0 | Some path->
    try In_channel.with_open_text path (fun input->
      Option.value ~default:0 (Option.bind (In_channel.input_line input) (fun s->int_of_string_opt(String.trim s))))
    with Sys_error _->0 in
  let resident_bytes () =
    try In_channel.with_open_text "/proc/self/status" (fun input->
      let rec read ()=match In_channel.input_line input with
        | None->0
        | Some line when String.starts_with ~prefix:"VmRSS:" line->
          (match String.split_on_char '\t' line |> List.rev with
           | value::_->(match String.split_on_char ' ' (String.trim value) with
              | number::_->1024*Option.value ~default:0 (int_of_string_opt number)
              | []->0)
           | []->0)
        | Some _->read () in read ())
    with Sys_error _->0 in
  fun ()->max (cgroup_bytes ()) (resident_bytes ())

let solve ~check ~deadline ~memory ~reclaim ~defer queries run =
  let queries=Array.of_list queries in
  let answers=Array.map snd queries in
  let pending=Array.to_list(Array.mapi(fun i answer->i,answer)answers)
    |> List.filter_map(fun (i,answer)->if Option.is_none answer then Some i else None) in
  let memory_used=memory_reader () in
  let sample=ref 0. and limit=memory/10*9 in
  let attempt round until i =
    let query,_=queries.(i) in
    let check_run () =
      check();
      let now=Unix.gettimeofday() in
      if now>=until then raise(Slice Time);
      if now>= !sample then begin
        sample:=now+.0.2;
        if memory_used ()>=limit then raise(Slice Memory)
      end in
    try
      sample:=0.;
      check_run();
      answers.(i)<-Some(run ~check:check_run query);
      None
    with (Slice _ | Out_of_memory | Status.Error(Status.Out_of_memory,_)) as exn->
      let why=match exn with Slice why->why | _->Memory in
      defer query round why;
      reclaim ();
      Some(i,why) in
  let rec sweep round count = function
    | []->[]
    | i::rest->
      let now=Unix.gettimeofday() in
      let remaining=max 0. (deadline-.now) in
      let share=remaining/.float_of_int count in
      let seconds=if round=1 then min 120. (share/.2.) else share in
      let deferred=attempt round (min deadline (now+.seconds)) i in
      let later=sweep round (count-1) rest in
      Option.to_list deferred @ later in
  let pending=if List.length pending<=1 then pending else
    List.map fst (sweep 1 (List.length pending) pending) in
  let missed=sweep 2 (List.length pending) pending in
  if List.exists(fun (_,why)->why=Time)missed then
    Status.fail Timeout "property time budget exhausted";
  if missed<>[] then Status.fail Out_of_memory "property memory budget exhausted";
  Array.to_list(Array.map Option.get answers)
