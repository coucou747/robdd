open Colored_pnml
open Model
open Lib_mcc
module R = Colored_parametric_symbolic
module B = R.B

let color={name="color";size=3;domain=Enumeration true}
let dot={name="dot";size=1;domain=Dot}
let var v={sort=color;value=Variable v}
let literal sort n={sort;value=Constant n}
let bag values=List.fold_left(fun bag (rank,n)->add_token rank (Z.of_int n) bag)Int_map.empty values
let place id sort initial={id;sort;initial=bag initial}
let arc place color={place;inscription=Number(Z.one,color)}
let event id variables guard inputs outputs={id;variables;guard;inputs;outputs}
let uniform x=List.init 3 (fun rank->rank,x)
let get (marking:Simulation.marking) = Array.to_list marking.bags |> List.map Int_map.bindings

let explore (model:Model.t) each =
  let plans=Simulation.prepare model in
  let pending=Queue.create () and seen=Simulation.States.create 16 in
  let add marking =
    if not(Simulation.States.mem seen marking) then begin
      Simulation.States.add seen marking ();
      Queue.add marking pending
    end in
  add(Simulation.initial model);
  let rows=ref [] in
  while not(Queue.is_empty pending) do
    let marking=Queue.take pending in
    let edges=Array.map(fun plan->
      let successors=ref [] in
      each ~check:ignore model plan marking (fun env next->
        assert(Model.check_guard ~check:ignore env plan.Simulation.event.guard);
        let before=Bindings.bags ~check:ignore env plan.event.inputs in
        let after=Bindings.bags ~check:ignore env plan.event.outputs in
        assert(Option.map get (Simulation.successor marking before after)=Some(get next));
        successors:=get next::!successors;
        add next);
      List.sort_uniq compare !successors)plans in
    rows:=(get marking,edges)::!rows
  done;
  List.sort compare !rows

let symbolic_edges (model:Model.t) expected =
  let open R in
  let check=ignore in
  let initial=Simulation.initial model in
  let aggregate=Colored_input.aggregate ~check model initial in
  let events=Array.map(fun e->Option.get(Parametric.compile e))model.events in
  let layout=layout ~check model events aggregate in
  let estimated=estimate_partitions model layout events in
  let partitions=Array.mapi(fun i (e:Parametric.event)->
    let variables,_=estimated.(i) in
    let search=Bindings.prepare ~check model {e.original with variables} in
    let parts=ref [] in
    Bindings.complete ~partial:true ~check search (Array.make (Array.length model.variables) (-1))
      (fun env->parts:=partition ~check model layout e env::!parts);
    !parts)events in
  let vars=Array.to_list layout.places |> List.concat_map(fun p->
    Array.to_list p.fields |> List.concat_map(fun field->Array.to_list field.old)) in
  let encode marking =
    let places=Array.mapi(fun i (p:Model.place)->{p with initial=Int_map.of_list (List.nth marking i)})model.places in
    initialize {model with places} layout in
  let decode assignment =
    let value bits=Array.fold_left(fun (n,i) b->
      (if B.fetch (fun variable->List.assoc variable assignment) b then Z.logor n (Z.shift_left Z.one i) else n),i+1)
      (Z.zero,0)bits |> fst in
    Array.to_list(Array.mapi(fun p (place:Model.place)->
      List.init place.sort.size Fun.id |> List.fold_left(fun marking rank->
        let count,_=tokens false layout.places.(p) rank in
        add_token rank (value count) marking)Int_map.empty |> Int_map.bindings)model.places) in
  List.iter(fun (marking,edges)->
    let state=encode marking in
    Array.iteri(fun event expected->
      let successors=List.fold_left(fun union (source,rename,condition)->
        B.(union ||| and_exists_flip source rename state condition))B.f partitions.(event) in
      let found=ref [] in
      B.iter(fun assignment->found:=decode assignment::!found)vars successors;
      assert(List.sort_uniq compare !found=expected))edges)expected;
  aggregate

let () =
  let x=var 0 and y=var 1 and z=var 2 in
  let next={x with value=Shift(x,1)} in
  let requests=[arc 0 x;arc 1 y;arc 1 z;arc 2 y] in
  let model={places=[|place "state" color [0,1];place "tokens" color [0,1;1,2;2,1];
    place "quality" color (uniform 1);place "goal" dot []|];
    variables=[|color;color;color|];
    events=[|
      event "joint_read" [0;1;2] (And[Compare(Eq,y,z);Compare(Ne,x,y)])
        requests [arc 0 next;arc 1 y;arc 1 z;arc 2 y];
      event "win" [] True [arc 0 (literal color 1)] [arc 3 (literal dot 0)];
    |]} in
  let expected=explore model Simulation.each_firing in
  assert(List.length expected=3);
  assert(explore model Simulation.each_projected_firing=expected);
  let aggregate=symbolic_edges model expected in
  let partial=ref [] in
  let answers,_=R.solve ~check:ignore ~memory:(128*1024*1024)
    ~progress:(fun ~details:_ _->()) ~on_bound:(fun id n->partial:=(id,n)::!partial)
    ~known:["quality",Z.of_int 3] model aggregate ["goal",[3];"quality",[2]] in
  assert(List.assoc "goal" answers=Z.one);
  assert(List.assoc "quality" answers=Z.of_int 3);
  assert(!partial=["goal",Z.one]);
  print_endline "Projected colored joins and ROBDD images agree with exhaustive bindings"

let () =
  let owner=var 0 and request=var 1 in
  let model={places=[|place "free" dot [0,1];place "occupied" color [];
                     place "ready" color (uniform 1);place "refused" color []|];
    variables=[|color;color|];
    events=[|
      event "take" [0] True [arc 0 (literal dot 0)] [arc 1 owner];
      event "release" [0] True [arc 1 owner] [arc 0 (literal dot 0)];
      event "refuse" [0;1] True [arc 1 owner;arc 2 request] [arc 1 owner;arc 3 request];
      event "refuse_other" [0;1] (Compare(Ne,owner,request))
        [arc 1 owner;arc 2 request] [arc 1 owner;arc 3 request];
    |]} in
  let plan=Parametric.unfold ~check:ignore ~factor_reads:true model in
  assert(Array.length plan.model.places=5);
  (match plan.factors with
   | [factor] -> assert(factor.event=2 && factor.multiplier=Z.of_int 3)
   | _->assert false);
  let without_aux bags=List.filteri(fun i _->i<4)bags in
  let original=explore model Simulation.each_firing in
  let factored=explore plan.model Simulation.each_firing |> List.map(fun (marking,edges)->
    without_aux marking,Array.map(fun successors->List.map without_aux successors |> List.sort_uniq compare)edges)
    |> List.sort compare in
  assert(original=factored);
  ignore(symbolic_edges plan.model (explore plan.model Simulation.each_firing));
  print_endline "Factored reads preserve projected reachability and retain correlated guards"

let () =
  let x=var 0 in
  let model={places=[|place "source" color (uniform 1);place "relay" color [];
                     place "target" color []|];
             variables=[|color|];
             events=[|
               event "start" [0] True [arc 0 x] [arc 1 x];
               event "finish" [0] True [arc 1 x] [arc 2 x]
             |]} in
  let initial=Simulation.initial model in
  let net=Colored_input.aggregate ~check:ignore model initial in
  let deadline=Unix.gettimeofday()+.5. in
  let increased=Colored_upper_witness.increase ~check:ignore ~deadline model net initial
    ~places:[1] ~target:(Z.of_int 3) in
  (match increased with
   | Some(marking,path)->assert(Simulation.token_total marking 1=Z.of_int 3 && List.length path=3)
   | None->assert false);
  let exact=ref None in
  let config={Config.defaults with exam="UpperBounds";workers=1} in
  Colored_upper_witness.run ~check:ignore ~timeout:5. config model net ["goal",["target"]]
    ~observe:(fun id n concrete->
      assert(id="goal" && n=Z.of_int 3);
      exact:=concrete);
  (match !exact with
   | Some(marking,path)->assert(Simulation.token_total marking 2=Z.of_int 3 && List.length path=6)
   | None->assert false);
  let locked={model with events=[|model.events.(0);
    {model.events.(1) with guard=Compare(Ne,x,x)}|]} in
  let bad=Colored_upper_witness.concretize ~check:ignore ~deadline:(Unix.gettimeofday()+.5.)
    locked initial (Simulation.prepare locked) (Hashtbl.of_seq(List.to_seq["start",0;"finish",1]))
    ["start",Z.one;"finish",Z.one] in
  assert(Option.is_none bad);
  print_endline "Colored upper-bound witnesses reach certified targets and reject infeasible aggregate paths"

let () =
  let x=var 0 in
  let model={places=[|place "source" color (uniform 1);place "relay" color [];
                     place "buffer" color [];place "target" color []|];
             variables=[|color|];
             events=[|
               event "start" [0] True [arc 0 x] [arc 1 x];
               event "prepare" [0] True [arc 1 x] [arc 2 x];
               event "finish" [0] True [arc 2 x] [arc 3 x];
               event "unrealizable" [0] (Compare(Ne,x,x)) [arc 1 x] [arc 3 x];
             |]} in
  let check=ignore in
  let initial=Simulation.initial model in
  let net=Colored_input.aggregate ~check model initial in
  let ceiling=Z.of_int 3 and pool=[1;2;3] in
  assert(Colored_upper_witness.common_ceiling ~check ~timeout:2. net pool ceiling);
  assert(not(Colored_upper_witness.common_ceiling ~check ~timeout:2. net pool (Z.pred ceiling)));
  let deadline=Unix.gettimeofday()+.5. in
  let seed,prefix=Option.get(Colored_upper_witness.increase ~check ~deadline model net initial
    ~places:[1] ~target:ceiling) in
  let config={Config.defaults with exam="UpperBounds";workers=1} in
  let final,path=Option.get(Colored_upper_witness.extend ~check ~deadline model net config
    ~pool ~ceiling ~initial:seed ~prefix ~target:3) in
  assert(Simulation.token_total final 3=ceiling);
  assert(List.length path=9);
  assert(List.for_all(fun step->step.Colored_upper_witness.event<>3)path);
  assert(List.filteri(fun i _->i<3)path=prefix);
  print_endline "Colored witness reuse certifies a joint ceiling and reroutes an infeasible suffix"
