open Lib_mcc

module Check (B : Robdds.Intf.S with type var = int) = struct
  module S = Symbolic.Make(B)
  module Forward = Ltl_reachability.Make(B)

  let run () =
    let net=Petri.{places=[|{id="left";initial=Z.of_int 96};
                            {id="right";initial=Z.zero}|];
      transitions=[|Arcs.transition "move" [0,Z.of_int 2] [1,Z.of_int 2];
                    Arcs.transition "return" [1,Z.of_int 2] [0,Z.of_int 2]|];metadata=[]} in
    let config={Config.defaults with workers=1;bounds="uniform";bound=Z.of_int 96;
      encoding="binary";relation="local";strategy="bfs-frontier"} in
    let model=S.Compile.compile net config in
    let expected=S.Explore.explore model in
    let forward_model=S.Model.with_block_delta model in
    assert((S.Model.config model).strategy="bfs-frontier");
    let attempts=ref 0 and saved=ref false and resumed=ref false in
    let state=Forward.create ~initial:(S.Model.initial model)
      ~blocks:(Array.length(S.Model.event_groups model))
      ~run:(fun ~check ~checkpoint ~on_reached ~on_closed->
        incr attempts;
        if !attempts>1 then begin
          assert(not(B.equals checkpoint.reached (S.Model.initial model)));
          resumed:=Array.exists Option.is_some checkpoint.closed
        end;
        let last=Array.fold_left(fun n->function None->n|Some(epoch,_)->max n epoch)
          0 checkpoint.closed in
        S.Explore.explore ~check ~resume:checkpoint.reached ~resume_verified:true
          ~resume_closed:checkpoint.closed ~on_reached
          ~on_block_closed:(fun index _ epoch root->
            on_closed index epoch root;
            if !attempts<=3 && epoch>last then begin
              saved:=true;raise(Property_schedule.Slice Property_schedule.Work)
            end)
          forward_model) in
    let slice ()=Forward.slice ~check:ignore ~seconds:5. ~memory:max_int ~reclaim:ignore state in
    let rec finish n=assert(n<10);match slice() with
      | Forward.Pending->finish(n+1)
      | Forward.Complete root->assert(B.equals root expected)
      | Forward.Disabled->assert false in
    finish 0;
    assert(!saved && !resumed && !attempts=4);
    assert((Forward.counters state).resumes=3);
    assert(not(Forward.release_incomplete state));
    (match slice() with Forward.Complete root->assert(B.equals root expected)|_->assert false);
    assert(!attempts=4);
    let abandoned_runs=ref 0 in
    let abandoned=Forward.create ~initial:(S.Model.initial model) ~blocks:0
      ~run:(fun ~check:_ ~checkpoint:_ ~on_reached ~on_closed:_ ->
        incr abandoned_runs;on_reached expected;
        raise(Property_schedule.Slice Property_schedule.Work)) in
    (match Forward.slice ~check:ignore ~seconds:1. ~memory:max_int ~reclaim:ignore abandoned with
     | Forward.Pending->()|_->assert false);
    assert(Forward.release_incomplete abandoned);
    assert(not(Forward.release_incomplete abandoned));
    (match Forward.slice ~check:ignore ~seconds:1. ~memory:max_int ~reclaim:ignore abandoned with
     | Forward.Disabled->()|_->assert false);
    assert(!abandoned_runs=1);
    let domain=S.Model.domain model in
    assert(B.equals B.(expected &&& domain) expected);
    let turns=ref 0 in
    let timed=Forward.create ~initial:B.f ~blocks:1
      ~run:(fun ~check ~checkpoint ~on_reached ~on_closed->
        incr turns;
        if !turns=1 then begin
          on_reached expected;on_closed 0 1 expected;
          while true do check() done;assert false
        end else begin
          assert(B.equals checkpoint.reached expected);
          assert(Option.is_some checkpoint.closed.(0));expected
        end) in
    (match Forward.slice ~check:ignore ~seconds:0.02 ~memory:max_int ~reclaim:ignore timed with
     | Forward.Pending->()|_->assert false);
    (match Forward.slice ~check:ignore ~seconds:1. ~memory:max_int ~reclaim:ignore timed with
     | Forward.Complete root->assert(B.equals root expected)|_->assert false);
    (* Caller cancellation must propagate, even with a completed checkpoint. *)
    let exception Cancelled in
    (match Forward.slice ~check:(fun()->raise Cancelled) ~seconds:1.
      ~memory:max_int ~reclaim:ignore state with
     | _->assert false | exception Cancelled->());
    let reclaimed=ref false in
    let failed=Forward.create ~initial:B.f ~blocks:0
      ~run:(fun ~check ~checkpoint:_ ~on_reached:_ ~on_closed:_->check();raise Out_of_memory) in
    let release ()=reclaimed:=true in
    (match Forward.slice ~check:ignore ~seconds:1. ~memory:max_int ~reclaim:release failed with
     | Forward.Disabled->assert(!reclaimed)|_->assert false);
    (match Forward.slice ~check:ignore ~seconds:1. ~memory:max_int ~reclaim:release failed with
     | Forward.Disabled->assert((Forward.counters failed).slices=1)|_->assert false)
end

let () =
  let budget=Ltl_reachability.budget ~timeout:3600. in
  assert(budget=60.);
  assert(Ltl_reachability.budget ~timeout:20.=1.);
  assert(Ltl_reachability.next_slice ~budget ~spent:0. ~slices:0 ~remaining:3600.=1.);
  assert(Ltl_reachability.next_slice ~budget ~spent:59.5 ~slices:5 ~remaining:3600.=0.5);
  assert(Ltl_reachability.next_slice ~budget ~spent:60. ~slices:5 ~remaining:3600.=0.);
  let module Table=Robdds.Table.Make(Symbolic.V) in
  let module T=Check(Table) in T.run();
  let module Native=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V) in
  let module N=Check(Native) in N.run();
  (* Certified feedback runs before optional exploration. Unwinding the latter
     must restore the enclosing observer for the next prepared model. *)
  let events=ref [] in
  let pass ()=ignore(Property_schedule.solve ~check:ignore
    ~deadline:(Unix.gettimeofday()+.1.) ~memory:max_int ~reclaim:ignore
    ~defer:(fun _ _ _->()) [] (fun ~check:_ _->())) in
  let exception Restart in
  Property_schedule.with_pass_observer (fun()->events:=1::!events) (fun()->
    (try Property_schedule.with_additional_pass_observer
      (fun()->events:=2::!events;raise Restart) pass with Restart->());
    assert(List.rev !events=[1;2]);
    events:=[];pass();assert(List.for_all((=)1) !events && !events<>[]));
  print_endline "Forward LTL exploration retains committed roots and block checkpoints on Table and C68MT"
