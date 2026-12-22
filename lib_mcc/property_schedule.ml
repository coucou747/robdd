type failure = Time | Work | Memory
exception Slice of failure

type attempt = {
  pass : int;
  budget_seconds : float;
  elapsed_seconds : float;
  outcome : string;
  termination_source : string;
  deferred_attempts : int;
  exception_message : string option;
  native_deadline : Robdds.C68MT.deadline_snapshot;
}

let max_deferred_attempts = 10_000

let pass_observer=Domain.DLS.new_key(fun()->ref ignore)
let with_pass_observer observe run =
  let slot=Domain.DLS.get pass_observer in
  let previous= !slot in
  Fun.protect ~finally:(fun()->slot:=previous) (fun()->slot:=observe;run())
let completed_pass () = !(Domain.DLS.get pass_observer) ()
let with_additional_pass_observer observe run =
  let previous= !(Domain.DLS.get pass_observer) in
  with_pass_observer (fun()->previous();observe()) run


let resident_bytes () =
  try In_channel.with_open_text "/proc/self/status" (fun input->
    let rec read ()=match In_channel.input_line input with
      | None->0
      | Some line when String.starts_with ~prefix:"VmRSS:" line->
        (match String.split_on_char ' ' (String.trim (String.sub line 6 (String.length line-6))) with
        | number::_->1024*Option.value ~default:0 (int_of_string_opt number)
        | []->0)
      | Some _->read () in
    read ())
  with Sys_error _->0

let memory_sampler ~resident ~cgroup () =
  match cgroup with
  | None->resident ()
  | Some read->max (resident ()) (read ())

let memory_reader () =
  let cgroup=match Sys.getenv_opt "MCC_MEMORY_CGROUP" with
    | Some path when path<>""->Some(Filename.concat path "memory.current")
    | _->None in
  let cgroup_bytes () =
    match cgroup with None->0 | Some path->
    try In_channel.with_open_text path (fun input->
      Option.value ~default:0 (Option.bind (In_channel.input_line input) (fun s->int_of_string_opt(String.trim s))))
    with Sys_error _->0 in
  memory_sampler ~resident:resident_bytes
    ~cgroup:(Option.map (fun _->cgroup_bytes) cgroup)

let solve ?(retry_work=false) ?(wide_slices=false) ?work_fallback
    ?(max_deferred_attempts=max_deferred_attempts)
    ?(on_attempt=(fun ~query:_ _->()))
    ~check ~deadline ~memory ~reclaim ~defer queries run =
  if max_deferred_attempts<0 then invalid_arg "negative property retry limit";
  let queries=Array.of_list queries in
  let answers=Array.map snd queries in
  let pending=Array.to_list(Array.mapi(fun i answer->i,answer)answers)
    |> List.filter_map(fun (i,answer)->if Option.is_none answer then Some i else None) in
  let memory_used=memory_reader () in
  let sample=ref 0. and limit=memory/10*9 in
  let deferred_attempts=ref 0 in
  let attempt run round until i =
    let query,_=queries.(i) in
    let started=Unix.gettimeofday() in
    let budget_seconds=max 0. (until-.started) in
    Robdds.C68MT.clear_deadline_snapshot();
    let report outcome termination_source exception_message =
      on_attempt ~query {
        pass=round;
        budget_seconds;
        elapsed_seconds=max 0. (Unix.gettimeofday()-.started);
        outcome;
        termination_source;
        deferred_attempts= !deferred_attempts;
        exception_message;
        native_deadline=Robdds.C68MT.deadline_snapshot ();
      } in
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
      let result=Robdds.C68MT.with_deadline
        ~seconds:(max 0. (until-.Unix.gettimeofday())) (fun()->run ~check:check_run query) in
      check_run();
      answers.(i)<-Some result;
      report "completed" "completed" None;
      None
    with (Slice _ | Robdds.C68MT.Deadline_exceeded | Out_of_memory | Status.Error(Status.Out_of_memory,_)) as exn->
      (match exn with
       | Robdds.C68MT.Deadline_exceeded ->
         let snapshot=Robdds.C68MT.deadline_snapshot() in
         if snapshot.valid &&
            (snapshot.raised_at_ns=0L || snapshot.raised_scope_id=0L ||
             not snapshot.raised_scope_expired ||
             snapshot.raised_at_ns<snapshot.raised_scope_until_ns) then begin
           report "deadline_invariant_violation" "native_deadline_invariant"
             (Some(Printf.sprintf
               "C raised Deadline_exceeded without an expired active scope (scope=%Ld raised_scope=%Ld raised_at=%Ld until=%Ld expired=%b)"
               snapshot.scope_id snapshot.raised_scope_id snapshot.raised_at_ns
               snapshot.raised_scope_until_ns snapshot.raised_scope_expired));
           failwith (Printf.sprintf
             "C deadline exception invariant failed (scope %Ld, raised scope %Ld)"
             snapshot.scope_id snapshot.raised_scope_id)
         end
       | _->());
      let why=match exn with Slice why->why | Robdds.C68MT.Deadline_exceeded->Time | _->Memory in
      incr deferred_attempts;
      let termination_source=match exn with
        | Slice Time->"ocaml_slice_deadline"
        | Robdds.C68MT.Deadline_exceeded->"native_deadline"
        | Slice Work->"work_budget"
        | Slice Memory | Out_of_memory | Status.Error(Status.Out_of_memory,_)->"memory_limit"
        | _->"exception" in
      report ("deferred_" ^ (match why with Time->"time"|Work->"work"|Memory->"memory"))
        termination_source (Some(Printexc.to_string exn));
      defer query round why;
      if why=Memory then reclaim ();
      if !deferred_attempts>max_deferred_attempts then
        failwith (Printf.sprintf
          "property scheduler exceeded %d deferred attempts (last pass %d)"
          max_deferred_attempts round);
      Some(i,why)
    | exn ->
      let backtrace=Printexc.get_raw_backtrace() in
      report "raised" "exception" (Some(Printexc.to_string exn));
      Printexc.raise_with_backtrace exn backtrace in
  let rec sweep round count = function
    | []->[]
    | i::rest->
      let now=Unix.gettimeofday() in
      let remaining=max 0. (deadline-.now) in
      let share=remaining/.float_of_int count in
      (* Every pending property gets a short turn before a difficult one
         can consume the remaining deadline. Later passes grow gradually. *)
      let cap=if round=1 then 5. else min (if wide_slices then 600. else 300.)
          (5. *. (3. ** float_of_int(min 8 (round-1)))) in
      let seconds=min cap (if round=1 then share/.2. else share) in
      let deferred=attempt run round (min deadline (now+.seconds)) i in
      let later=sweep round (count-1) rest in
      Option.to_list deferred @ later in
  let pending=List.map fst (sweep 1 (List.length pending) pending) in
  completed_pass();
  let work_retries=Array.make (Array.length queries) 0
  and memory_retries=Array.make (Array.length queries) 0 in
  let rec finish round pending =
    let missed=sweep round (List.length pending) pending in
    completed_pass();
    let retry,blocked=List.partition(fun (i,why)->
      retry_work && Unix.gettimeofday()<deadline &&
      match why with
      | Time->true
      | Memory->memory_retries.(i)<-memory_retries.(i)+1;memory_retries.(i)=1
      | Work->work_retries.(i)<-work_retries.(i)+1;work_retries.(i)<8)missed in
    if retry=[] then blocked else blocked @ finish (round+1) (List.map fst retry) in
  let missed=finish 2 pending in
  let missed=match missed,work_fallback with
    | [i,Work],Some fallback when Unix.gettimeofday()<deadline->
      Option.to_list(attempt fallback (2+work_retries.(i)) deadline i)
    | _->missed in
  if List.exists(fun (_,why)->why=Time)missed then Status.fail Timeout "property time budget exhausted";
  if List.exists(fun (_,why)->why=Work)missed then Status.fail Timeout "property work limit exhausted after alternative partitions";
  if missed<>[] then Status.fail Out_of_memory "property memory budget exhausted";
  Array.to_list(Array.map Option.get answers)
