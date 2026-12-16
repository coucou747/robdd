open Lib_mcc

let () =
  let attempts=ref 0 and reasons=ref [] in
  let result=Property_schedule.solve ~retry_work:true ~check:ignore
    ~deadline:(Unix.gettimeofday()+.5.) ~memory:max_int ~reclaim:ignore
    ~defer:(fun _ _ reason->reasons:=reason::!reasons) ["published",Some true;"work",None]
    (fun ~check _->
      check();incr attempts;
      if !attempts<3 then raise(Property_schedule.Slice Property_schedule.Work);
      false) in
  assert(result=[true;false] && !reasons=[Property_schedule.Work;Property_schedule.Work])

let () =
  let recovered=ref false in
  let result=Property_schedule.solve ~retry_work:true ~check:ignore
    ~deadline:(Unix.gettimeofday()+.5.) ~memory:max_int ~reclaim:ignore
    ~defer:(fun _ _ _->()) ["work",None]
    ~work_fallback:(fun ~check _->check();recovered:=true;true)
    (fun ~check _->check();raise(Property_schedule.Slice Property_schedule.Work)) in
  assert(result=[true] && !recovered)

module B=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S=Symbolic.Make(B)
module P=Property.Make(B)

let () =
  let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
      [|"source",1;"target",0;"left-guard",1;"right-guard",0|] in
  let tr id pre post=Petri.Arcs.transition id
      (List.map(fun i->i,Z.one)pre)(List.map(fun i->i,Z.one)post) in
  let net=Petri.{places;transitions=[|
    tr "move-left" [0;2] [1;2];
    tr "move-right" [0;3] [1;3];
    tr "switch" [2] [3];
    tr "switch-back" [3] [2]
  |];metadata=[]} in
  let make effect_fusion=S.compile net {Config.defaults with
      bounds="uniform";bound=Z.one;representation="relation";relation="local";
      effect_fusion;workers=1} in
  let plain=make false and fused=make true in
  let report=S.assignment_fusion_json fused |> Yojson.Safe.Util.member "preimage_effect_fusion" in
  let open Yojson.Safe.Util in
  assert(report |> member "families" |> to_int > 0);
  assert((report |> member "events_after" |> to_int) < (report |> member "events_before" |> to_int));
  let graph=Explicit.explore ~bound:Z.one net in
  Array.iter(fun marking->
    let target=S.marking fused marking in
    assert(B.equals (S.pre fused target) (S.pre plain (S.marking plain marking)));
    let cursor=S.start_preimage ~and_exists_bounded:B.and_exists_bounded fused target in
    let checks=ref 0 in
    let exception Slice in
    (try ignore(S.resume_preimage ~check:(fun()->incr checks;if !checks=3 then raise Slice)cursor);
         assert false
     with Slice->());
    assert(B.equals (S.pre fused target) (S.resume_preimage ~check:ignore cursor));
    let bounded ~work vars left right =
      if work=100_000 then None else B.and_exists_bounded ~work vars left right in
    assert(B.equals (S.pre fused target) (S.pre ~and_exists_bounded:bounded fused target));
    let bounded ~work vars left right =
      if work<4_000_000 then None else B.and_exists_bounded ~work vars left right in
    let cursor=S.start_preimage ~and_exists_bounded:bounded fused target in
    let rec finish budget =
      try S.resume_preimage ~check:ignore cursor with Property_schedule.Slice Property_schedule.Work->
        assert(budget>0);finish(budget-1) in
    assert(B.equals (S.pre fused target) (finish 12));
    Array.iter(fun (tr:Petri.transition)->
      let expected=Array.to_list(Array.mapi(fun i state->
        if Petri.enabled tr state then S.marking fused graph.states.(i) else B.f)graph.states)
        |> S.any in
      let actual=P.evaluate ~check:ignore fused (S.explore fused) (Property.Fireable[tr.id]) in
      assert(B.equals expected actual)
    )net.transitions
  )graph.states;
  print_endline "Same-delta preimage fusion preserves CTL predecessors and named fireability"

let () =
  let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
    [|"source",1;"trigger",0;"counter",0|] in
  let transitions=[|
    Petri.Arcs.transition "arm" [0,Z.one] [1,Z.one];
    Petri.Arcs.transition "grow" [1,Z.one] [1,Z.one;2,Z.of_int 2]
  |] in
  let model=S.compile Petri.{places;transitions;metadata=[]}
    {Config.defaults with bounds="uniform";bound=Z.one;strategy="block-closure";workers=1} in
  match S.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(witness.transition="grow");
    assert(List.exists(fun (violation:Bound.violation)->
      violation.place=2 && Z.equal violation.required (Z.of_int 2))witness.violations)
