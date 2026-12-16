open Lib_mcc

let z=Z.of_int
let move id pre post =
  let arcs=List.map (fun (i,n)->i,z n) in
  Petri.Arcs.transition id (arcs pre) (arcs post)
let net initial transitions =
  let places=Array.mapi (fun i n->Petri.{id=Printf.sprintf "%05d" i;initial=z n}) initial in
  Petri.{places;transitions=Array.of_list transitions;metadata=[]}

let check ()=()
let solve net blocks =
  let plan=Option.get (Interface_space.prepare ~check net blocks) in
  Interface_space.solve ~check ~memory:(512*1024*1024) ~progress:ignore plan

let compare_explicit net blocks =
  let result=solve net blocks in
  let plan=Option.get (Interface_space.prepare ~check net blocks) in
  let histogram=Interface_space.solve ~encoding:Histograms ~check ~memory:(100*1024*1024)
    ~progress:ignore plan in
  let graph=Explicit.explore ~bound:(z 10) net in
  let deadlocks=Array.fold_left (fun n es->if es=[] then n+1 else n) 0 graph.edges in
  assert (Z.equal result.states (z (Array.length graph.states)));
  assert (Z.equal result.deadlocks (z deadlocks));
  assert (Z.equal result.states histogram.states && Z.equal result.deadlocks histogram.deadlocks);
  result

let () =
  let base=net (Array.init 24(fun i->if i mod 3=0 then 1 else 0))
    (List.init 8(fun i->move ("split_"^string_of_int i) [3*i,1] [3*i+1,1;3*i+2,1])) in
  let places=Array.mapi(fun i (place:Petri.place)->
    {place with id=(List.nth ["idle";"left";"right"] (i mod 3))^"_"^string_of_int(i/3)})base.places in
  let plan=Option.get (Interface_space.discover ~check {base with places}) in
  assert(List.assoc "exchangeable_classes" (Interface_space.diagnostics plan)=`List[`Int 8]);
  let result=Interface_space.solve ~encoding:Histograms ~check ~memory:(100*1024*1024)
    ~progress:ignore plan in
  assert(Z.equal result.states (z 256) && Z.equal result.deadlocks Z.one)

let () =
  let base=net (Array.init 8(fun i->if i mod 2=0 then 1 else 0))
    (List.init 4(fun i->move ("set_"^string_of_int i) [2*i,1] [2*i+1,1])) in
  let places=Array.mapi(fun i (place:Petri.place)->
    {place with id=Printf.sprintf "%s_%d_%d" (if i mod 2=0 then "idle" else "done") (i/4) (i/2 mod 2)})base.places in
  let model={base with places} in
  let group=Option.get(Grid_symmetry.detect ~check ~prefer_axes:true model) in
  assert(List.length group.permutations=8);
  let stats=Grid_symmetry.metrics () in
  let explore stop_at_deadlock metrics=Grid_symmetry.explore ~check ~deadline:infinity
    ~limit:32 ~stop_at_deadlock metrics group model in
  assert(explore false stats=Grid_symmetry.Complete
    {markings=z 16;deadlocks=Z.one;firings=z 32;maximum_sum=z 4;maximum_place=Z.one});
  assert(stats.initial_enabled=4 && stats.initial_orbits=1 && stats.states<16);
  match explore true (Grid_symmetry.metrics ()) with
  | Grid_symmetry.Deadlock(path,markings)->assert(List.length path=4 && List.length markings=5)
  | _->assert false

let () =
  let net=net [|1;0;0;0;0|] [
    move "left" [0,1] [1,1];
    move "right" [0,1] [2,2];
  ] in
  let result=compare_explicit net [|0;0;0;1;2|] in
  assert(Z.equal result.states (z 3));
  assert(Z.equal result.deadlocks (z 2));
  assert(result.action_profiles_built=2);
  assert(result.action_profiles_reused>=1)

let () =
  let acquire=[
    move "acquire_a" [0,1] [1,2];
    move "acquire_b" [0,1] [2,2];
    move "acquire_b_alias" [0,1] [2,2];
  ] in
  let release=[move "release_a" [1,2] [0,1]; move "release_b" [2,2] [0,1]] in
  let blocks=[|0;1;2|] in
  (* With interface value zero, either resident can own the resource.
     A product of projections would also include both or neither. *)
  let terminal=compare_explicit (net [|1;0;0|] acquire) blocks in
  assert (Z.equal terminal.states (z 3));
  assert (Z.equal terminal.deadlocks (z 2));
  let cyclic=compare_explicit (net [|1;0;0|] (acquire @ release)) blocks in
  assert (Z.equal cyclic.states (z 3));
  assert (Z.equal cyclic.deadlocks Z.zero);
  ignore (compare_explicit (net [|1;0;0|] (move "global_stutter" [] []::acquire)) blocks);
  ignore (compare_explicit (net [|1;0;0|] (move "local_stutter" [1,2] [1,2]::acquire)) blocks);
  ignore (compare_explicit (net [|1;0;0;0|] (move "close_port" [0,1] [3,1]::acquire)) [|0;1;2;0|]);
  let cross_read=move "cross_read" [1,2;2,1] [1,2] in
  assert (Option.is_none (Interface_space.prepare ~check (net [|1;0;0|] (cross_read::acquire)) blocks))

let () =
  let n=65 in
  let places=Array.init (2*n) (fun i->if i mod 2=0 then 1 else 0) in
  let blocks=Array.init (2*n) (fun i->i/2+1) in
  let events=List.init n (fun i->move ("set_"^string_of_int i) [2*i,1] [2*i+1,1]) in
  let result=solve (net places events) blocks in
  assert (Z.equal result.states (Z.shift_left Z.one n));
  assert (Z.equal result.deadlocks Z.one);
  assert (result.rounds=1);
  assert (List.exists(fun entry->
    Yojson.Safe.Util.member "markings_examined" entry=`Int 2)result.local_closures);
  let plan=Option.get (Interface_space.prepare ~check (net places events) blocks) in
  let compressed=Interface_space.solve ~encoding:Histograms ~check ~memory:(100*1024*1024)
    ~progress:ignore plan in
  assert (Z.equal result.states compressed.states && Z.equal result.deadlocks compressed.deadlocks);
  assert (compressed.histogram_classes=[n])

let () =
  let rng=Random.State.make [|42|] in
  for case=1 to 12 do
    let names = [|0;0;1;1;2;2;3;3|] in
    let events=List.init 20 (fun i->
      let first=2*(1+Random.State.int rng 3) in
      let source=first+Random.State.int rng 2 and target=first+Random.State.int rng 2 in
      let pre,post=if Random.State.bool rng then
          [Random.State.int rng 2,1],[Random.State.int rng 2,1]
        else [],[] in
      move (Printf.sprintf "%d_%d" case i) ((source,1)::pre) ((target,1)::post)) in
    ignore (compare_explicit (net [|1;0;1;0;1;0;1;0|] events) names)
  done

let () =
  let names=[|0;0;1;1;1;2;2;2;3;3;3;4;4;4|] in
  let initial=[|1;0;1;0;0;1;0;0;1;0;0;1;0;0|] in
  (* Nonconsecutive members of each class must be grouped together. Both
     classes can move the same interface token as they change local value. *)
  let transitions=List.concat_map (fun (block,shared)->
    let first=2+3*block in
    let event name pre post=move (Printf.sprintf "%s_%d" name block) pre post in
    [event "advance" [shared,1;first,1] [1-shared,1;first+1,1];
     event "continue" [first+1,1] [first+2,1];
     event "restore" [first+2,1] [first,1]]
  ) [0,0;1,1;2,0;3,1] in
  let model=net initial transitions in
  let info=Interface_space.diagnostics (Option.get (Interface_space.prepare ~check model names)) in
  assert (List.assoc "exchangeable_classes" info=`List [`Int 2;`Int 2]);
  ignore (compare_explicit model names)

let () =
  let names=[|0;0;1;1;1;2;2;2|] in
  let initial=[|1;0;1;0;0;1;0;0|] in
  (* Read arcs can enable different local closures before and after the
     shared firing. The latter requires one resident still in its first state. *)
  let events=List.concat_map (fun p->
    [move (Printf.sprintf "prepare_%d" p) [0,1;p,1] [0,1;p+1,1];
     move (Printf.sprintf "close_%d" p) [0,1;p,1] [1,1;p+2,1];
     move (Printf.sprintf "finish_%d" p) [1,1;p+1,1] [1,1;p+2,1]]
  ) [2;5] in
  let result=compare_explicit (net initial events) names in
  assert (Z.equal result.states (z 9));
  assert (Z.equal result.deadlocks (z 4));
  assert (result.rounds=2)

let () =
  (* The shared swap exchanges both resource slots and the corresponding
     local holding slots. The place IDs contain no color indices. *)
  let initial=[|1;1;1;0;0;0;1;0;0;0|] in
  let blocks=[|0;0;1;1;1;1;2;2;2;2|] in
  let events=List.concat_map (fun first->
    let a=first+1 and b=first+2 and done_=first+3 in
    [move (Printf.sprintf "take_a_%d" first) [0,1;first,1] [a,1];
     move (Printf.sprintf "take_b_%d" first) [1,1;first,1] [b,1];
     move (Printf.sprintf "release_a_%d" first) [a,1] [0,1;done_,1];
     move (Printf.sprintf "release_b_%d" first) [b,1] [1,1;done_,1]]
  ) [2;6] in
  let model=net initial events in
  let names=[|"orchard";"garden";"seed";"pear";"plum";"done";
    "bud";"fig";"apple";"over"|] in
  let model={model with Petri.places=Array.mapi (fun i (p:Petri.place)->{p with id=names.(i)}) model.places} in
  let graph=Explicit.explore ~bound:(z 10) model in
  let test plan =
    let info=Interface_space.diagnostics plan in
    assert (List.assoc "interface_renamings" info=`Int 1);
    let reused=ref 0 in
    let result=Interface_space.solve ~check ~memory:(100*1024*1024)
      ~progress:(fun (p:Interface_space.checkpoint)->
        reused:=p.canonicalized_interface_outputs+p.skipped_symmetric_outputs) plan in
    assert (!reused>0);
    assert (Z.equal result.states (z (Array.length graph.states)));
    assert (Z.equal result.deadlocks Z.one) in
  test (Option.get (Interface_space.prepare ~check model blocks));
  let discovered=Option.get (Interface_space.discover ~check model) in
  assert (List.assoc "exchangeable_classes" (Interface_space.diagnostics discovered)=`List [`Int 2]);
  test discovered;
  let asymmetric={model with Petri.transitions=Array.append model.transitions
    [|move "only_orchard" [0,1;3,1] [5,1]|]} in
  let plan=Option.get (Interface_space.prepare ~check asymmetric blocks) in
  assert (List.assoc "interface_renamings" (Interface_space.diagnostics plan)=`Int 0);
  ignore (compare_explicit asymmetric blocks)

let () =
  (* Reuse the local closure across symmetric interfaces with different
     enabled read arcs. A hold of both resources can cause a deadlock. *)
  let events=List.concat_map (fun first->
    let rule name pre post=move (Printf.sprintf "%s_%d" name first) pre post in
    List.concat_map (fun (resource,other,held)->
      [rule ("take"^string_of_int resource) [resource,1;first,1] [held,1];
       rule ("check"^string_of_int resource) [other,1;held,1] [other,1;held+1,1];
       rule ("release"^string_of_int resource) [held+1,1] [resource,1;first,1]]
    ) [0,1,first+1;1,0,first+3]
  ) [2;7] in
  let model=net [|1;1;1;0;0;0;0;1;0;0;0;0|] events in
  let plan=Option.get (Interface_space.prepare ~check model [|0;0;1;1;1;1;1;2;2;2;2;2|]) in
  assert (List.assoc "interface_renamings" (Interface_space.diagnostics plan)=`Int 1);
  let result=compare_explicit model [|0;0;1;1;1;1;1;2;2;2;2;2|] in
  assert (result.skipped_symmetric_outputs>0);
  assert (Z.equal result.deadlocks (z 2));
  let phases=ref [] in
  let fallback=Interface_space.solve ~saturation_budget:0 ~check ~memory:(100*1024*1024)
    ~progress:(fun (p:Interface_space.checkpoint)->phases:=p.phase::!phases) plan in
  assert (fallback.saturation_fallback=Some "initial_local_closure");
  assert (List.mem "single_step_image" !phases);
  assert (Z.equal result.states fallback.states && Z.equal result.deadlocks fallback.deadlocks);
  assert (fallback.skipped_symmetric_outputs>0)

let () =
  (* After the shared token is removed, the two interface slots are equal.
     The stabilizer must retain both corresponding resident histories. *)
  let events=List.concat_map (fun first->
    List.concat_map (fun (shared,pending,finished)->
      [move (Printf.sprintf "take_%d_%d" first shared) [first,1] [shared,1;pending,1];
       move (Printf.sprintf "finish_%d_%d" first shared) [shared,1;pending,1] [finished,1]]
    ) [0,first+1,first+3;1,first+2,first+4]
  ) [2;7] in
  let model=net [|0;0;1;0;0;0;0;1;0;0;0;0|] events in
  let result=compare_explicit model [|0;0;1;1;1;1;1;2;2;2;2;2|] in
  assert (Z.equal result.deadlocks (z 4));
  assert (result.skipped_symmetric_outputs>0)

let () =
  let events=List.concat_map (fun first->
    List.init 3 (fun shared->
      move (Printf.sprintf "take_%d_%d" first shared)
        [shared,1;first,1] [first+1+shared,1])
  ) [3;7] in
  let model=net [|1;1;1;1;0;0;0;1;0;0;0|] events in
  let names=[|"port0";"port1";"port2";"idle_left";"hold0_left";"hold1_left";"hold2_left";
    "idle_right";"hold0_right";"hold1_right";"hold2_right"|] in
  let model={model with Petri.places=Array.mapi (fun i (p:Petri.place)->{p with id=names.(i)}) model.places} in
  let plan=Option.get (Interface_space.prepare ~check model [|0;0;0;1;1;1;1;2;2;2;2|]) in
  assert (List.assoc "resource_orbits" (Interface_space.diagnostics plan)=`List [`Int 3]);
  let result=Interface_space.solve ~check ~memory:(100*1024*1024) ~progress:ignore plan in
  assert (Z.equal result.states (z 13));
  assert (Z.equal result.deadlocks (z 6));
  assert (result.skipped_symmetric_outputs>0);
  let automatic=Interface_space.solve ~check ~memory:(100*1024*1024) ~progress:ignore
    (Option.get (Interface_space.discover ~check model)) in
  assert (Z.equal automatic.states result.states && Z.equal automatic.deadlocks result.deadlocks)

let () =
  let n=72 in
  let initial=Array.init (1+2*n) (fun i->if i=0 then n else i mod 2) in
  let blocks=Array.init (1+2*n) (fun i->if i=0 then 0 else (i-1)/2+1) in
  let events=List.init n (fun i->move ("set_"^string_of_int i) [0,1;2*i+1,1] [2*i+2,1]) in
  let plan=Option.get (Interface_space.prepare ~check (net initial events) blocks) in
  let result=Interface_space.solve ~saturation_budget:0 ~probe_round:4 ~check
    ~memory:(512*1024*1024) ~progress:ignore plan in
  assert (result.encoding_trials<>[]);
  let open Yojson.Safe.Util in
  let trial=List.hd result.encoding_trials in
  assert (member "round" trial=`Int 4);
  assert (member "class_size" trial=`Int n);
  assert (member "histogram" trial<>`Null);
  assert ((member "histogram" trial |> member "nodes_allocated" |> to_int) <
          (member "tuple" trial |> member "nodes_allocated" |> to_int));
  assert (List.exists (fun trial->
    member "baseline" trial=`String "histogram" && member "tuple" trial<>`Null
  ) (List.tl result.encoding_trials));
  assert (Z.equal result.states (Z.shift_left Z.one n));
  assert (Z.equal result.deadlocks Z.one)
