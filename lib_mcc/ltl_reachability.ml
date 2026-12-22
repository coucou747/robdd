(* Give temporal products the first scheduling pass. The optional global
   closure subsequently gets a small fraction of the original time limit. *)
let budget ~timeout = min 60. (max 0. (timeout *. 0.05))

let next_slice ~budget ~spent ~slices ~remaining =
  max 0. (min (budget-.spent)
    (min (remaining*.0.05) (min 10. (3. ** float_of_int(min 3 slices)))))

module Make (B : Robdds.Intf.S) = struct
  type checkpoint = { reached : B.t; closed : (int * B.t) option array }
  type t = {
    initial : B.t;
    run : check:(unit -> unit) -> checkpoint:checkpoint ->
      on_reached:(B.t -> unit) -> on_closed:(int -> int -> B.t -> unit) -> B.t;
    mutable reached : B.t;
    closed : (int * B.t) option array;
    mutable complete : B.t option;
    mutable disabled : bool;
    mutable slices : int;
    mutable seconds : float;
  }
  type outcome = Pending | Complete of B.t | Disabled
  type counters = { slices : int; resumes : int; seconds : float }
  exception Slice

  let create ~initial ~blocks ~run =
    if blocks<0 then invalid_arg "negative block count";
    {initial;run;reached=initial;closed=Array.make blocks None;complete=None;
     disabled=false;slices=0;seconds=0.}
  let disable t =
    t.reached<-t.initial;
    Array.fill t.closed 0 (Array.length t.closed) None;
    t.complete<-None;t.disabled<-true
  let release_incomplete t = match t.complete with
    | Some _ -> false
    | None ->
      let was_enabled=not t.disabled in
      disable t;
      was_enabled
  let counters (t:t) = {slices=t.slices;resumes=max 0 (t.slices-1);seconds=t.seconds}
  let slice ~check ~seconds ~memory ~reclaim (t:t) =
    if not(Float.is_finite seconds) || seconds<0. || memory<=0 then
      invalid_arg "forward exploration budget";
    check();
    match t.complete with
    | Some root->Complete root
    | None when t.disabled->Disabled
    | None when seconds=0.->Pending
    | None->
      let started=Unix.gettimeofday() in
      let until=started+.seconds in
      let memory_used=Property_schedule.memory_reader() in
      let next_sample=ref 0. in
      let check_slice ()=
        check();
        let now=Unix.gettimeofday() in
        if now>=until then raise Slice;
        if now>= !next_sample then begin
          next_sample:=now+.0.2;
          if memory_used()>=memory/10*9 then raise Out_of_memory
        end in
      t.slices<-t.slices+1;
      let result=Fun.protect ~finally:(fun()->
        t.seconds<-t.seconds+.Unix.gettimeofday()-.started) (fun()->
        try
          let root=Robdds.C68MT.with_deadline ~seconds (fun()->
            t.run ~check:check_slice
              ~checkpoint:{reached=t.reached;closed=Array.copy t.closed}
              ~on_reached:(fun root->t.reached<-root)
              ~on_closed:(fun index epoch root->
                if index<0 || index>=Array.length t.closed || epoch<0 then
                  invalid_arg "invalid forward block checkpoint";
                t.closed.(index)<-Some(epoch,root))) in
          t.reached<-root;t.complete<-Some root;Complete root
        with
        | Slice | Robdds.C68MT.Deadline_exceeded |
          Property_schedule.Slice Property_schedule.Work->Pending
        | Out_of_memory | Status.Error(Status.Out_of_memory,_) |
          Property_schedule.Slice Property_schedule.Memory->
          disable t;reclaim();Disabled) in
      check();result
end
