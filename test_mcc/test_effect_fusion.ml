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
  let make effect_fusion=S.Compile.compile net {Config.defaults with
      bounds="uniform";bound=Z.one;representation="relation";relation="local";
      effect_fusion;workers=1} in
  let plain=make false and fused=make true in
  let report=S.Diagnostics.assignment_fusion_json fused |> Yojson.Safe.Util.member "preimage_effect_fusion" in
  let open Yojson.Safe.Util in
  assert(report |> member "families" |> to_int > 0);
  assert((report |> member "events_after" |> to_int) < (report |> member "events_before" |> to_int));
  let graph=Explicit.explore ~bound:Z.one net in
  Array.iter(fun marking->
    let target=S.Model.marking fused marking in
    assert(B.equals (S.Image.pre fused target) (S.Image.pre plain (S.Model.marking plain marking)));
    let cursor=S.Image.start_preimage ~and_exists_bounded:B.and_exists_bounded fused target in
    let checks=ref 0 in
    let exception Slice in
    (try ignore(S.Image.resume_preimage ~check:(fun()->incr checks;if !checks=3 then raise Slice)cursor);
         assert false
     with Slice->());
    assert(B.equals (S.Image.pre fused target) (S.Image.resume_preimage ~check:ignore cursor));
    let bounded ~work vars left right =
      if work=100_000 then None else B.and_exists_bounded ~work vars left right in
    assert(B.equals (S.Image.pre fused target) (S.Image.pre ~and_exists_bounded:bounded fused target));
    let bounded ~work vars left right =
      if work<4_000_000 then None else B.and_exists_bounded ~work vars left right in
    let cursor=S.Image.start_preimage ~and_exists_bounded:bounded fused target in
    let rec finish budget =
      try S.Image.resume_preimage ~check:ignore cursor with Property_schedule.Slice Property_schedule.Work->
        assert(budget>0);finish(budget-1) in
    assert(B.equals (S.Image.pre fused target) (finish 12));
    Array.iter(fun (tr:Petri.transition)->
      let expected=Array.to_list(Array.mapi(fun i state->
        if Petri.enabled tr state then S.Model.marking fused graph.states.(i) else B.f)graph.states)
        |> S.Arithmetic.any in
      let actual=P.evaluate ~check:ignore fused (S.Explore.explore fused) (Property.Fireable[tr.id]) in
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
  let model=S.Compile.compile Petri.{places;transitions;metadata=[]}
    {Config.defaults with bounds="uniform";bound=Z.one;strategy="block-closure";workers=1} in
  match S.Explore.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(witness.transition="grow");
    assert(List.exists(fun (violation:Bound.violation)->
      violation.place=2 && Z.equal violation.required (Z.of_int 2))witness.violations)

let () =
  let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
    [|"counter",1;"trigger",0;"gate",0|] in
  let transitions=[|
    Petri.Arcs.transition "clear" [0,Z.one] [1,Z.one];
    Petri.Arcs.transition "arm" [1,Z.one] [2,Z.one];
    Petri.Arcs.transition "grow" [2,Z.one] [2,Z.one;0,Z.one]
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let model=S.Compile.compile net {Config.defaults with bounds="uniform";bound=Z.one;
    strategy="block-delta";group=1;workers=1} in
  match S.Explore.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(witness.transition="grow");
    assert(S.Diagnostics.overflow_static_pruned model>0);
    assert(List.exists(fun (violation:Bound.violation)->
      violation.place=0 && Z.equal violation.required (Z.of_int 2))witness.violations)

let () =
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"left";"right";"done";"counter";"spare"|] in
  let event id input output=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs input) (arcs output) in
  let net=Petri.{places;transitions=[|
    event "switch" [0] [1];
    event "finish_left" [0] [2;3];
    event "finish_right" [1] [2;3];
    event "park" [2] [4];
    event "grow" [] [3]
  |];metadata=[]} in
  let config=Config.{defaults with bounds="uniform";bound=Z.of_int 4;workers=1} in
  let m=S.Compile.compile net config in
  assert(Array.length (S.Model.events m)=5);
  assert(Array.length (S.Model.image_events m)=4);
  let left=S.Model.marking m [|Z.one;Z.zero;Z.zero;Z.of_int 2;Z.zero|] in
  let right=S.Model.marking m [|Z.zero;Z.one;Z.zero;Z.of_int 2;Z.zero|] in
  let sources=B.(left ||| right) in
  let original=Array.to_list (S.Model.events m) |> List.map(fun e->S.Image.image m e sources) |> S.Arithmetic.any in
  assert(B.equals (S.Image.post m sources) original);
  let target=S.Model.marking m [|Z.zero;Z.zero;Z.one;Z.of_int 3;Z.zero|] in
  let original=Array.to_list (S.Model.events m) |> List.map(fun e->S.Image.preimage m e target) |> S.Arithmetic.any in
  assert(B.equals (S.Image.pre m target) original)

let () =
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"a";"b";"done"|] in
  let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
  let transitions=[|move "choose_a" 0 1;move "choose_b" 0 2;
    move "finish_a" 1 3;move "reset_b" 2 0;move "choose_a_again" 0 1|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with relation="groups-same-write";strategy="block-closure";workers=1} in
  Config.validate config;
  let m=S.Compile.compile net config in
  assert(Array.length (S.Model.events m)=Array.length transitions);
  assert(Array.length (S.Model.image_events m)=1);
  let graph=Explicit.explore ~bound:Z.one net in
  let reached=S.Explore.explore m in
  assert(Z.equal (Z.of_string(B.count_exact (S.Model.vars m) reached))
    (Z.of_int(Array.length graph.states)));
  Array.iteri(fun i marking->
    let point=S.Model.marking m marking in
    let successors=List.map(fun (_,j)->S.Model.marking m graph.states.(j))graph.edges.(i) |> S.Arithmetic.any in
    assert(B.equals (S.Image.post m point) successors);
    Array.iter(fun (event:Petri.transition)->
      let expected=Petri.enabled event marking in
      let guard=P.evaluate ~check:ignore m point (Property.Fireable[event.id]) in
      assert(expected=not(B.equals guard B.f)))transitions)graph.states

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"a";"b";"done";"counter"|] in
  let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
  let transitions=[|move "choose_a" 0 1;move "choose_b" 0 2;
    move "finish_a" 1 3;move "reset_b" 2 0;
    Petri.Arcs.transition "grow" [] [4,Z.one]|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with relation="groups-same-write";strategy="block-closure";
    bounds="uniform";bound=Z.of_int 1023;workers=1} in
  let plan=Symbolic.prepare net config in
  let m=S.Compile.compile_prepared ~backend:Config.Table plan net config in
  let union=Array.find_opt(fun event->S.Model.event_id event="choose_a")(S.Model.image_events m)
    |> Option.get in
  let written=S.Model.event_write_set union in
  assert(List.exists(fun v->v>List.hd written && not(List.mem v written))(S.Model.vars m));
  let point i=S.Model.marking m [|Z.one;Z.zero;Z.zero;Z.zero;Z.of_int i|] in
  let source=B.(point 43 ||| point 711) in
  let expected=Array.to_list (S.Model.events m) |> List.filter(fun e->S.Model.event_id e<>"grow")
    |> List.map(fun e->S.Image.image m e source) |> S.Arithmetic.any in
  assert(B.equals (S.Image.image m union source) expected)

let () =
  let places=Array.map(fun id->Petri.{id;initial=Z.zero})[|"sum";"left";"right"|] in
  let transitions=[|
    Petri.Arcs.transition "inc_left" [] [0,Z.one;1,Z.one];
    Petri.Arcs.transition "inc_right" [] [0,Z.one;2,Z.one]
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with strategy="block-delta";group=1;workers=1} in
  let plan=Symbolic.prepare ~marking_certificates:true net config in
  let model=S.Compile.compile_prepared ~backend:Config.C68mt plan net config in
  let reduction=Option.get (S.Model.reduction model) in
  assert((Reduction.implied_bounds reduction).(0));
  assert(Z.equal (S.Model.bounds model).(0) (Z.of_int 2));
  assert(List.length(S.Model.vars model)=2);
  let both=S.Model.marking model [|Z.of_int 2;Z.one;Z.one|] in
  let bits=S.Model.token_bits model 0 in
  assert(B.equals (B.(&&&) both bits.(1)) both);
  match S.Explore.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(List.exists(fun (violation:Bound.violation)->violation.place<>0)witness.violations)

let () =
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"a";"b";"end"|] in
  let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
  let transitions=[|move "finish" 2 3;move "advance" 1 2;move "start" 0 1|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let graph=Explicit.explore ~bound:Z.one net in
  List.iter(fun relation->
    let model=S.Compile.compile net {Config.defaults with strategy="block-delta";relation;
      group=1;workers=1} in
    let expected=Array.to_list(Array.map(S.Model.marking model)graph.states) |> S.Arithmetic.any in
    assert(B.equals (S.Explore.explore model) expected)
  )["local";"partitioned"]

let () =
  let groups=130 in
  let places=Array.init (1+4*groups)(fun i->
    Petri.{id=string_of_int i;initial=if i>0 && (i-1) mod 4=0 then Z.one else Z.zero}) in
  let transitions=Array.init (1+3*groups)(fun i->
    if i=3*groups then Petri.Arcs.transition "positive" [0,Z.one] [0,Z.one]
    else
      let source=1+4*(i/3)+(i mod 3) in
      let post=(source+1,Z.one)::(if i mod 3=2 then [0,Z.one] else []) in
      Petri.Arcs.transition ("move"^string_of_int i) [source,Z.one] post) in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with auto_strat=true;workers=1} in
  let plan=Symbolic.prepare ~marking_certificates:true net config in
  let reduction,layout=match plan with
    | Symbolic.Reduced(reduction,layout,_)->reduction,layout
    | Symbolic.Legacy _->assert false in
  assert(Config.backend layout.required=Config.C68mt);
  assert(List.mem_assoc 0 (Reduction.equations reduction));
  let grouped=Auto_strategy.keep_exclusive_codes_together ~check:ignore net reduction layout
    |> Option.get in
  let positions=Option.get grouped.positions in
  let expected=Array.to_list(Array.mapi(fun group width->
    List.init (Z.to_int width)(fun bit->group,bit))layout.widths) |> List.concat in
  assert(positions=expected);
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  B.with_budget ~memory:(512*1024*1024) ~check:ignore (fun()->
    let plan=Symbolic.Reduced(reduction,grouped,[]) in
    let model=S.Compile.compile_prepared ~backend:Config.Table plan net config in
    let positive=Array.find_opt(fun event->S.Model.event_id event="positive")(S.Model.events model)
      |> Option.get |> S.Model.event_guard in
    assert(B.count_nodes positive<8*groups);
    assert(B.equals B.f (B.(&&&) positive (S.Model.initial model)));
    let inserted=Array.fold_left(fun marking tr->Petri.fire tr marking)
      (Petri.initial net) (Array.sub transitions 0 3) in
    let point=S.Model.marking model inserted in
    assert(B.equals point (B.(&&&) point positive)))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* Wide, mostly read-only state fields exercise local composition frames
     beyond the original 8-bit variable domain. *)
  let length=10 and reserves=18 in
  let gate=length+1 in
  let places=Array.init (gate+1+reserves)(fun i->
    Petri.{id="p"^string_of_int i;
      initial=Z.of_int(if i=0 || i=gate then 1 else if i>gate then 32768 else 0)}) in
  let moves=Array.init length(fun i->
    Petri.Arcs.transition ("move"^string_of_int i) [i,Z.one] [i+1,Z.one]) in
  let spend=Array.init reserves(fun i->
    Petri.Arcs.transition ("spend"^string_of_int i) [gate,Z.one;gate+1+i,Z.one] []) in
  let discard=Petri.Arcs.transition "discard" [gate,Z.one] [] in
  let net=Petri.{places;transitions=Array.concat[moves;spend;[|discard|]];metadata=[]} in
  let config=Config.{defaults with strategy="block-delta";group=length;order="interaction";workers=1} in
  let plan=Symbolic.prepare net config in
  assert(Config.backend (Symbolic.required_variables plan)=Config.C68mt);
  let graph=Explicit.explore ~bound:(Z.of_int 32768) net in
  B.with_budget ~memory:(512*1024*1024) ~check:ignore (fun()->
    let make ()=S.Compile.compile_prepared ~and_exists_assign:B.and_exists_assign ~backend:Config.Table plan net config in
    let model=make() in
    let expected=Array.to_list(Array.map(S.Model.marking model)graph.states) |> S.Arithmetic.any in
    let reached=S.Explore.explore ~and_exists_bounded:B.and_exists_bounded ~shortcut_variable_limit:1024 model in
    assert(B.equals expected reached);
    assert(List.assoc "calls" (List.assoc "and_exists_assign" (B.statistics ()))>0);
    let filtered=S.Compile.compile_prepared ~and_exists_assign:B.and_exists_assign
      ~and_exists_assign_except:B.and_exists_assign_except ~backend:Config.Table plan net config in
    let reached=S.Explore.explore ~shortcut_budget:(fun _->None) filtered in
    assert(B.equals expected reached);
    assert(List.assoc "calls" (List.assoc "and_exists_assign_except" (B.statistics ()))>0);
    let metrics=S.Diagnostics.block_power_metrics model in
    assert(List.assoc "block_power_hits" metrics<> `Int 0);
    let sliced=make() in
    let reached=S.Explore.explore ~close_below:B.close_below sliced in
    assert(B.equals expected reached);
    assert(List.assoc "suffix_successes" (S.Diagnostics.block_power_metrics sliced)<> `Int 0);
    let fallback=make() in
    let reached=S.Explore.explore ~and_exists_bounded:B.and_exists_bounded ~shortcut_variable_limit:1024
      ~shortcut_budget:(fun _->None) fallback in
    assert(B.equals reached (Array.to_list(Array.map(S.Model.marking fallback)graph.states) |> S.Arithmetic.any));
    let metrics=S.Diagnostics.block_power_metrics fallback in
    assert(List.assoc "block_power_probes" metrics<> `Int 0);
    assert(List.assoc "block_power_plans" metrics=`Int 0);
    let partial=make() in
    let compositions=ref 0 in
    let limited ~work vars a b =
      if not(B.VarsSet.is_empty vars) then incr compositions;
      if !compositions=2 then None else B.and_exists_bounded ~work vars a b in
    let reached=S.Explore.explore ~and_exists_bounded:limited ~shortcut_variable_limit:1024 partial in
    assert(B.equals reached (Array.to_list(Array.map(S.Model.marking partial)graph.states) |> S.Arithmetic.any));
    let metrics=S.Diagnostics.block_power_metrics partial in
    assert(List.assoc "block_power_max" metrics=`Int 2);
    assert(List.assoc "block_power_hits" metrics<> `Int 0);
    let a=B.asserttrue 50 and b=B.asserttrue 49 in
    let vars=B.VarsSet.from_list [50] in
    assert(B.and_exists_bounded ~work:1 vars a b=None);
    assert(B.equals (Option.get(B.and_exists_bounded ~work:100 vars a b)) b))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let places=Array.init 8(fun i->
    Petri.{id="p"^string_of_int i;initial=if i=0 || i=7 then Z.one else Z.zero}) in
  let moves=Array.init 6(fun i->
    Petri.Arcs.transition ("move"^string_of_int i) [i,Z.one] [i+1,Z.one]) in
  let grow=Petri.Arcs.transition "grow" [6,Z.one] [6,Z.one;7,Z.one] in
  let net=Petri.{places;transitions=Array.append moves [|grow|];metadata=[]} in
  let config=Config.{defaults with strategy="block-delta";group=6;bounds="uniform";
    bound=Z.one;workers=1} in
  let plan=Symbolic.prepare net config in
  B.with_budget ~memory:(512*1024*1024) ~check:ignore (fun()->
    let model=S.Compile.compile_prepared ~backend:Config.Table plan net config in
    match S.Explore.explore ~and_exists_bounded:B.and_exists_bounded
      ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
    | _->assert false
    | exception Bound.Overflow witness->
      assert(witness.transition="grow");
      assert(List.assoc "block_power_images" (S.Diagnostics.block_power_metrics model)<> `Int 0);
      assert(List.exists(fun (violation:Bound.violation)->
        violation.place=7 && Z.equal violation.required (Z.of_int 2))witness.violations))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let config=Config.{defaults with bounds="uniform";bound=Z.one;strategy="block-delta";
    group=2;order="interaction";workers=1} in
  let places=Array.map(fun (id,n)->Petri.{id;initial=Z.of_int n})
    [|"counter",0;"ready_a",1;"ready_b",1;"left",1;"right",0|] in
  let transitions=[|
    Petri.Arcs.transition "switch" [3,Z.one] [4,Z.one];
    Petri.Arcs.transition "back" [4,Z.one] [3,Z.one];
    Petri.Arcs.transition "inc_a" [1,Z.one] [0,Z.one];
    Petri.Arcs.transition "inc_b" [2,Z.one] [0,Z.one];
    Petri.Arcs.transition "discard_a" [1,Z.one] [];
    Petri.Arcs.transition "discard_b" [2,Z.one] []
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let old=Symbolic.prepare net config in
  let old_schema=Option.get(Symbolic.restart_schema config old) in
  let config2={config with bound=Z.of_int 2;order="bit-interleaved";group=1} in
  let next=Symbolic.prepare net config2 in
  let next=Option.get(Symbolic.align_restart_plan ~check:ignore old_schema config2 next) in
  let next_schema=Option.get(Symbolic.restart_schema config2 next) in
  let mapping,zeros=Option.get(Symbolic.restart_mapping old_schema next_schema) in
  assert(zeros<>[]);
  B.with_budget ~memory:(512*1024*1024) ~check:ignore (fun()->
    let model=S.Compile.compile_prepared ~backend:Config.Table old net config in
    let saved=ref (S.Model.initial model) and verified=ref None in
    let watermarks=Hashtbl.create 8 in
    let on_block_closed index transition_ids epoch root=
      Hashtbl.replace watermarks index Symbolic.{transition_ids;epoch;root} in
    let sample=ref [] in
    let profile=S.Diagnostics.create_bfs_profile(fun details->sample:=details) in
    let profiled_intersects a b=
      S.Diagnostics.sample_bfs_profile profile (Unix.gettimeofday());
      assert(List.assoc "active_operation" !sample=`String "overflow_intersections");
      assert(List.assoc "active_overflow_predicate" !sample<>`Null);
      B.intersects a b in
    (match S.Explore.explore ~on_reached:(fun states->saved:=states) ~profile
       ~on_verified:(fun states->verified:=Some states) ~on_block_closed ~intersects:profiled_intersects
       ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
     | _->assert false
     | exception Bound.Overflow _->());
    let seed=B.rename_with_zeros ~mapping ~zeros !saved in
    let reference=B.(&&&) (B.rename_variables (B.VarsMap.from_list mapping) !saved)
      (B.conj(List.map B.assertfalse zeros)) in
    assert(B.equals seed reference);
    let model2=S.Compile.compile_prepared ~backend:Config.Table next net config2 in
    assert(B.count_exact (S.Model.vars model) !saved=B.count_exact (S.Model.vars model2) seed);
    let graph=Explicit.explore ~bound:(Z.of_int 2) net in
    let expected=Array.to_list(Array.map(S.Model.marking model2)graph.states) |> S.Arithmetic.any in
    assert(B.equals B.f (B.(&&&) seed (B.not' expected)));
    assert(B.equals expected (S.Explore.explore ~resume:seed model2));
    assert(Symbolic.restart_checks_preserved old_schema next_schema);
    assert(not(Symbolic.restart_checks_preserved next_schema old_schema));
    let checked=Option.get !verified in
    S.Explore.check_overflow model checked;
    let verified_seed=B.rename_with_zeros ~mapping ~zeros checked in
    let model3=S.Compile.compile_prepared ~backend:Config.Table next net config2 in
    let first=ref true in
    let on_states _=if !first then begin
      first:=false;assert(S.Diagnostics.overflow_predicates model3=0)
    end in
    assert(B.equals expected (S.Explore.explore ~resume:verified_seed ~resume_verified:true
      ~on_states ~intersects:B.intersects model3));
    assert(not !first);
    let model_with_closed=S.Compile.compile_prepared ~backend:Config.Table next net config2 in
    let old_watermarks=Hashtbl.to_seq_values watermarks |> List.of_seq in
    let matched=Symbolic.match_block_checkpoints (S.Explore.block_transition_ids model_with_closed) old_watermarks in
    assert(Array.exists Option.is_some matched);
    let widened=B.rename_with_zeros_many ~mapping ~zeros
      (Array.to_list matched |> List.filter_map(fun c->Option.map(fun c->c.Symbolic.root)c)) in
    let remaining=ref widened in
    let resume_closed=Array.map(Option.map(fun c->
      let root=List.hd !remaining in remaining:=List.tl !remaining;
      c.Symbolic.epoch,root))matched in
    assert(B.equals expected (S.Explore.explore ~resume:verified_seed ~resume_verified:true
      ~resume_closed ~intersects:B.intersects model_with_closed));
    assert(S.Diagnostics.images model_with_closed<S.Diagnostics.images model3);
    (* Skipping the already checked root must still report new overflow
       witnesses during subsequent images. *)
    let model4=S.Compile.compile_prepared ~backend:Config.Table old net config in
    (match S.Explore.explore ~resume:checked ~resume_verified:true ~intersects:B.intersects
       ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model4 with
     | _->assert false
     | exception Bound.Overflow _->());
    let prefix=B.((asserttrue 30 &&& assertfalse 31) ||| (assertfalse 30 &&& asserttrue 31)) in
    let root=B.(&&&) prefix (B.assertfalse 8) in
    let closed,calls,hits=Option.get(B.close_below ~level:8
      ~close:(fun ~check:_ root->B.remove_variables (B.VarsSet.from_list [8]) root) root) in
    assert(B.equals closed prefix && calls=1 && hits>0))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let open B in
  let old=[0;2;5;6;9;14] in
  let inputs=Array.of_list(List.map asserttrue old) in
  let random=Random.State.make [|42|] in
  let rec formula depth =
    if depth=0 then inputs.(Random.State.int random (Array.length inputs)) else
    match Random.State.int random 3 with
    | 0->not'(formula(depth-1))
    | 1->formula(depth-1) &&& formula(depth-1)
    | _->formula(depth-1) ||| formula(depth-1) in
  let roots=t::f::List.init 100(fun _->formula 4) in
  List.iter(fun a->List.iter(fun b->
    let expected=not(equals f (a &&& b)) in
    assert(intersects a b=expected);
    assert(intersects b a=expected))roots)roots;
  List.iter(fun (positions,zeros)->
    let mapping=List.combine old positions in
    List.iter(fun root->
      let actual=rename_with_zeros ~mapping ~zeros root in
      let expected=rename_variables (VarsMap.from_list mapping) root &&&
        conj(List.map assertfalse zeros) in
      assert(equals actual expected);
      assert(count_exact old root=count_exact (positions@zeros) actual))roots
  )[
    [1;4;7;9;14;20],[0;3;5;6;8;10;12;13;16;21];
    [0;1;2;3;5;6],[4;7;18];
    old,[1;3;4;7;8;10;11;12;13;15]
  ];
  let exception Stop in
  let zeros=List.init 2048(fun i->i+30) in
  (match with_operation_check ~check:(fun()->raise Stop) (fun()->
    rename_with_zeros ~mapping:[] ~zeros t) with
   | _->assert false
   | exception Stop->());
  assert(equals (rename_with_zeros ~mapping:[] ~zeros:[3;7] t)
    (assertfalse 3 &&& assertfalse 7))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let places=Array.map(fun id->Petri.{id;initial=Z.zero})[|"counter_a";"counter_b"|] in
  let transitions=[|
    Petri.Arcs.transition "inc_a" [] [0,Z.one];
    Petri.Arcs.transition "inc_b" [] [1,Z.one]
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with workers=1;strategy="block-delta";order="interaction"} in
  let prepare ?previous a =
    let plan=Symbolic.prepare ~floor_bounds:[|Z.of_int a;Z.one|] net config in
    let plan=Option.get(Symbolic.reserve_restart_plan ~check:ignore ?previous config plan) in
    plan,Option.get(Symbolic.restart_schema config plan) in
  let old,old_schema=prepare 1 in
  let next,next_schema=prepare ~previous:old_schema 2 in
  let wider,wider_schema=prepare ~previous:next_schema 16 in
  let check_identity before after count =
    let mapping,zeros=Option.get(Symbolic.restart_mapping before after) in
    assert(List.for_all(fun (a,b)->a=b)mapping);
    assert(List.length zeros=count);
    mapping,zeros in
  let mapping,zeros=check_identity old_schema next_schema 1 in
  let mapping2,zeros2=check_identity next_schema wider_schema 3 in
  B.with_budget ~memory:(512*1024*1024) ~check:ignore (fun()->
    let old_model=S.Compile.compile_prepared ~backend:Config.Table old net config in
    let next_model=S.Compile.compile_prepared ~backend:Config.Table next net config in
    let wider_model=S.Compile.compile_prepared ~backend:Config.Table wider net config in
    assert(List.length(S.Model.vars old_model)=2);
    assert(S.Model.required_variables old_model>List.length(S.Model.vars old_model));
    assert(S.Model.required_variables next_model=S.Model.required_variables old_model);
    let marking model a=S.Model.marking model [|Z.of_int a;Z.one|] in
    let extra=B.rename_with_zeros ~mapping ~zeros (marking old_model 1) in
    assert(B.equals extra (marking next_model 1));
    let inc model=Array.find_opt(fun e->S.Model.event_id e="inc_a")(S.Model.image_events model) |> Option.get in
    assert(B.equals (S.Image.image next_model (inc next_model) extra) (marking next_model 2));
    let extra2=B.rename_with_zeros ~mapping:mapping2 ~zeros:zeros2 (marking next_model 2) in
    assert(B.equals extra2 (marking wider_model 2));
    assert(B.equals (S.Image.image wider_model (inc wider_model) (marking wider_model 15))
      (marking wider_model 16)))

let () =
  let module S=Symbolic.Make(B) in
  let places=Array.map(fun id->Petri.{id;initial=Z.zero})[|"counter_a";"counter_b"|] in
  let transitions=[|
    Petri.Arcs.transition "inc_a" [] [0,Z.one];
    Petri.Arcs.transition "inc_b" [] [1,Z.one]
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with workers=1;strategy="block-delta";order="interaction"} in
  let prepare ?previous a =
    let plan=Symbolic.prepare ~floor_bounds:[|Z.of_int a;Z.one|] net config in
    let plan=Option.get(Symbolic.reserve_restart_plan ~check:ignore ?previous config plan) in
    plan,Option.get(Symbolic.restart_schema config plan) in
  let old,old_schema=prepare 1 in
  let next,next_schema=prepare ~previous:old_schema 2 in
  let wider,wider_schema=prepare ~previous:next_schema 16 in
  let check_identity before after count =
    let mapping,zeros=Option.get(Symbolic.restart_mapping before after) in
    assert(List.for_all(fun (a,b)->a=b)mapping);
    assert(List.length zeros=count);
    mapping,zeros in
  let mapping,zeros=check_identity old_schema next_schema 1 in
  let mapping2,zeros2=check_identity next_schema wider_schema 3 in
  B.with_operation_check ~check:ignore (fun()->
    let old_model=S.Compile.compile_prepared ~backend:Config.C68mt old net config in
    let next_model=S.Compile.compile_prepared ~backend:Config.C68mt next net config in
    let wider_model=S.Compile.compile_prepared ~backend:Config.C68mt wider net config in
    assert(List.length(S.Model.vars old_model)=2);
    assert(S.Model.required_variables old_model>List.length(S.Model.vars old_model));
    assert(S.Model.required_variables next_model=S.Model.required_variables old_model);
    let marking model a=S.Model.marking model [|Z.of_int a;Z.one|] in
    let extra=B.rename_with_zeros ~mapping ~zeros (marking old_model 1) in
    assert(B.equals extra (marking next_model 1));
    let inc model=Array.find_opt(fun e->S.Model.event_id e="inc_a")(S.Model.image_events model) |> Option.get in
    assert(B.equals (S.Image.image next_model (inc next_model) extra) (marking next_model 2));
    let extra2=B.rename_with_zeros ~mapping:mapping2 ~zeros:zeros2 (marking next_model 2) in
    assert(B.equals extra2 (marking wider_model 2));
    assert(B.equals (S.Image.image wider_model (inc wider_model) (marking wider_model 15))
      (marking wider_model 16)))

let () =
  (* A native operation loop does not call the OCaml cancellation hook.
     Its scope must still expire, leaving the fast property a fair turn. *)
  let point=B.asserttrue 0 in
  let attempts=ref 0 and fast=ref false and passes=ref 0 in
  let defer _ _ = function Property_schedule.Time->() | _->assert false in
  let result=Property_schedule.with_pass_observer (fun()->incr passes) (fun()->
    Property_schedule.solve ~retry_work:true ~check:ignore
      ~deadline:(Unix.gettimeofday()+.0.4) ~memory:max_int ~reclaim:ignore ~defer
      ["slow",None;"fast",None]
      (fun ~check:_ id->
        if id="fast" then begin fast:=true;2 end else begin
          incr attempts;
          if !attempts=1 then begin while true do ignore B.(point &&& point) done end;
          assert(!fast);1
        end)) in
  assert(result=[1;2] && !attempts=2 && !passes>=2);
  let deadline_point=B.asserttrue 0 in
  let journalled=ref 0 and final_attempt=ref None in
  (try
     ignore(Property_schedule.solve ~retry_work:true ~max_deferred_attempts:3 ~check:ignore
       ~deadline:(Unix.gettimeofday()+.5.)
       ~memory:max_int ~reclaim:ignore
       ~on_attempt:(fun ~query attempt->
         assert(query="stuck");
         incr journalled;
         final_attempt:=Some attempt)
       ~defer:(fun _ _ why->assert(why=Property_schedule.Time))
       ["stuck",None]
       (fun ~check:_ _->
         Robdds.C68MT.with_deadline ~seconds:0. (fun()->
           ignore B.(deadline_point &&& deadline_point))))
   with Failure message->
     assert(String.starts_with ~prefix:"property scheduler exceeded 3 deferred attempts" message));
  assert(!journalled=4);
  (match !final_attempt with
   | Some attempt->
     assert(attempt.deferred_attempts=4);
     assert(attempt.outcome="deferred_time");
     assert(attempt.termination_source="native_deadline");
     assert(attempt.native_deadline.valid && attempt.native_deadline.expired);
     assert(attempt.native_deadline.raised_scope_expired);
     assert(attempt.native_deadline.raised_at_ns>=attempt.native_deadline.raised_scope_until_ns)
   | None->assert false);
  let probe_evaluations=ref 0 and probe_forces=ref 0 in
  let timed_out_probe=lazy(
    incr probe_evaluations;
    try
      Robdds.C68MT.with_deadline ~seconds:0. (fun()->
        ignore B.(deadline_point &&& deadline_point);
        Some true)
    with Robdds.C68MT.Deadline_exceeded->None) in
  let after_timeout=Property_schedule.solve ~check:ignore
    ~deadline:(Unix.gettimeofday()+.1.) ~memory:max_int ~reclaim:ignore
    ~defer:(fun _ _ _->assert false) ["first",None;"second",None]
    (fun ~check:_ _->incr probe_forces;Option.is_none(Lazy.force timed_out_probe)) in
  assert(after_timeout=[true;true] && !probe_forces=2 && !probe_evaluations=1);
  let directory=Filename.temp_file "ctl-deadline-journal-" "" in
  Sys.remove directory;
  Unix.mkdir directory 0o700;
  let previous=Sys.getenv_opt "MCC_RUN_DIR" in
  Fun.protect ~finally:(fun()->
    Unix.putenv "MCC_RUN_DIR" (Option.value ~default:"" previous);
    Sys.remove(Filename.concat directory "ctl-deadline-journal.jsonl");
    Unix.rmdir directory) (fun()->
    Unix.putenv "MCC_RUN_DIR" directory;
    Progress.append_jsonl "ctl-deadline-journal.jsonl" (`Assoc["event",`String "attempt"]);
    Progress.journal_failure "INTERNAL_ERROR" "synthetic failure";
    let entries=In_channel.with_open_text
      (Filename.concat directory "ctl-deadline-journal.jsonl") (fun input->
        In_channel.input_all input |> String.split_on_char '\n'
        |> List.filter_map(fun line->if line="" then None else Some(Yojson.Safe.from_string line))) in
    match entries with
    | [`Assoc attempt;`Assoc terminal]->
      assert(List.assoc "event" attempt=`String "attempt");
      assert(List.assoc "status" terminal=`String "INTERNAL_ERROR");
      assert(List.assoc "message" terminal=`String "synthetic failure")
    | _->assert false);
  let outside=ref 0 in
  Property_schedule.with_pass_observer(fun()->incr outside)(fun()->
    let exception Stop in
    (try Property_schedule.with_pass_observer(fun()->raise Stop)(fun()->
       Property_schedule.solve ~check:ignore ~deadline:(Unix.gettimeofday()+.1.)
         ~memory:max_int ~reclaim:ignore ~defer: (fun _ _ _->()) [] (fun ~check:_ _->())) |> ignore
     with Stop->());
    ignore(Property_schedule.solve ~check:ignore ~deadline:(Unix.gettimeofday()+.1.)
      ~memory:max_int ~reclaim:ignore ~defer:(fun _ _ _->()) [] (fun ~check:_ _->())));
  assert(!outside>=1)

let () =
  let net=Petri.{places=[|{id="left";initial=Z.one};{id="right";initial=Z.zero}|];
    transitions=[|Arcs.transition "forward" [0,Z.one] [1,Z.one];
                  Arcs.transition "return" [1,Z.one] [0,Z.one]|];metadata=[]} in
  let config=Config.{defaults with workers=1;bounds="uniform";bound=Z.one;
    group=8;effect_fusion=false;relation="local"} in
  let plan=Symbolic.prepare net config in
  let model=S.Compile.compile_prepared ~backend:Config.C68mt
    ~and_exists_many:B.and_exists_many ~and_exists_many_bounded:B.and_exists_many_bounded
    ~and_exists_assign:B.and_exists_assign ~and_exists_assign_except:B.and_exists_assign_except
    ~and_exists_flip_bounded:B.and_exists_flip_bounded plan net config in
  let events=S.Model.events model in
  assert(Array.for_all(fun e->match S.Model.event_update e with S.Simple _->true|_->false)events);
  let target=S.Model.domain model in
  let expected=Array.to_list(Array.map(fun e->S.Image.preimage model e target)events) |> S.Arithmetic.any in
  let before=Robdds.C68MT.stats() in
  assert(B.equals expected (S.Image.pre model target));
  assert(B.equals expected (S.Image.pre ~and_exists_bounded:B.and_exists_bounded model target));
  let after=Robdds.C68MT.stats() in
  assert(after.batch_calls>before.batch_calls && after.batch_sources>before.batch_sources);
  let known=S.Model.initial model in
  let image=S.Image.post model target in
  let filtered=S.Image.post ~exclude:known model target in
  assert(B.equals filtered B.(image &&& not' known));
  assert((Robdds.C68MT.stats()).assign_except_calls>after.assign_except_calls);
  print_endline "MCC selects native projection batches and fused exclusion"
