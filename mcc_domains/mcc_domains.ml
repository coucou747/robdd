let in_parallel_phase=Domain.DLS.new_key (fun()->false)

let count ~workers ~jobs =
  if Domain.DLS.get in_parallel_phase then 1
  else max 1 (min jobs (min workers (Domain.recommended_domain_count ())))

let iter ~workers length f =
  let lanes=count ~workers ~jobs:length in
  if lanes=1 then
    for i=0 to length-1 do f i done
  else begin
    let chunk=max 1 (min 128 (length/(lanes*8))) in
    let next=Atomic.make (lanes*chunk) in
    let failure=Atomic.make None in
    let record exn =
      let backtrace=Printexc.get_raw_backtrace () in
      ignore(Atomic.compare_and_set failure None (Some(exn,backtrace))) in
    let rec run first =
      if first<length && Option.is_none (Atomic.get failure) then begin
        for i=first to min length (first+chunk)-1 do
          if Option.is_none (Atomic.get failure) then f i
        done;
        run (Atomic.fetch_and_add next chunk)
      end in
    let worker lane =
      Domain.DLS.set in_parallel_phase true;
      Fun.protect ~finally:(fun()->Domain.DLS.set in_parallel_phase false)(fun()->
        try run (lane*chunk) with exn->record exn) in
    let spawned=ref [] in
    (try
       for lane=1 to lanes-1 do
         spawned:=Domain.spawn (fun()->worker lane)::!spawned
       done;
       worker 0
     with exn->record exn);
    List.iter (fun domain->try Domain.join domain with exn->record exn) !spawned;
    match Atomic.get failure with
    | Some(exn,backtrace)->Printexc.raise_with_backtrace exn backtrace
    | None->()
  end

let init ~workers length f =
  if count ~workers ~jobs:length=1 then Array.init length f else begin
    let results=Array.make length None in
    iter ~workers length (fun i->results.(i)<-Some(f i));
    Array.map Option.get results
  end
