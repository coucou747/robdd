open Colored_pnml
open Model
open Lib_mcc

let () =
  let open Colored_pnml.Model in
  let sort name size={name;size;domain=Enumeration true} in
  let jobs=sort "jobs" 2 and workers=sort "workers" 3 in
  let pair={name="pair";size=6;domain=Product[|jobs;workers|]} in
  let expression={sort=pair;value=Tuple[|
    {sort=jobs;value=Variable 0};{sort=workers;value=Variable 1}|]} in
  let arc place={place;inscription=Number(Z.one,expression)} in
  let full=List.init 6 (fun i->i,Z.one) |> List.to_seq |> Int_map.of_seq in
  let model={
    places=[|{id="source";sort=pair;initial=full};
      {id="destination";sort=pair;initial=Int_map.empty};
      {id="anchor";sort=workers;initial=Int_map.singleton 0 Z.one}|];
    events=[|{id="move";inputs=[arc 0];outputs=[arc 1];guard=True;variables=[0;1]}|];
    variables=[|jobs;workers|]} in
  let check=ignore in
  let swaps=Colored_orbits.detect ~check model in
  assert(List.map(fun swap->swap.Colored_orbits.sort)swaps=["jobs";"workers"]);
  let discarded=ref 0 in
  let result=Colored_orbits.upper_bounds ~check ~deadline:(Unix.gettimeofday()+.5.)
    ~progress:(fun ~details _->match List.assoc "discarded_bindings" details with
      | `Int n->discarded:=n | _->assert false)
    model ["max",["destination"]] in
  assert(result=Some["max",Z.of_int 6] && !discarded>0)
module B = Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module R = Colored_parametric_symbolic.Make(B)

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

let () =
  let x=var 0 in
  let places=[|place "empty" color [];place "relay" color [];place "out" color [];
    place "live" color [0,1]|] in
  let events=[|event "blocked" [0] True [arc 0 x] [arc 1 x];
    event "blocked_next" [0] True [arc 1 x] [arc 2 x];
    event "enabled" [0] True [arc 3 x] [arc 3 x]|] in
  let model={places;events;variables=[|color|]} in
  let static,dead=Unfold.static_markings ~check:ignore model in
  assert(static=[|true;true;true;true|] && dead=[|true;true;false|]);
  let path=Filename.temp_file "static-colored" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
    Out_channel.with_open_bin path (Unfold.write ~check:ignore ~max_bytes:4096 model);
    let unfolded=Pnml.parse path in
    assert(Array.length unfolded.Petri.places=1 && Array.length unfolded.transitions=1);
    let maps=Xml.load path |> Xml.one "net" |> Xml.one "toolspecific" |> Xml.one "transitions" in
    assert(List.map(fun node->Xml.attr "id" node,List.length(Xml.elements node))(Xml.elements maps)
      =["blocked",0;"blocked_next",0;"enabled",1]));
  let live=[|place "choice" color [0,1];place "left" color [];place "right" color [];
    place "never" color [];place "after" color []|] in
  let events=[|event "left" [0] True [arc 0 x] [arc 1 x];
    event "right" [0] True [arc 0 x] [arc 2 x];
    event "blocked" [0] True [arc 1 x;arc 2 x] [arc 3 x];
    event "blocked_next" [0] True [arc 3 x] [arc 4 x]|] in
  let model={places=live;events;variables=[|color|]} in
  let _,before=Unfold.static_markings ~check:ignore model in
  let path=Filename.temp_file "certified-empty-colored" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
    assert(before=[|false;false;false;false|]);
    Out_channel.with_open_bin path
      (Unfold.write ~empty_places:["never"] ~check:ignore ~max_bytes:4096 model);
    let unfolded=Pnml.parse path in
    let maps=Xml.load path |> Xml.one "net" |> Xml.one "toolspecific" |> Xml.one "transitions" in
    assert(Array.length unfolded.transitions=6);
    assert(List.map(fun node->Xml.attr "id" node,List.length(Xml.elements node))(Xml.elements maps)
      =["left",3;"right",3;"blocked",0;"blocked_next",0]))

let () =
  let x=var 0 and y=var 1 and z=var 2 in
  let places=[|place "stock" color (uniform 1);place "used" color [];
    place "waiting" color (uniform 1);place "ready" color []|] in
  let consume=event "make" [0;1;2] (Compare(Ne,x,y))
    [arc 0 x;arc 0 y;arc 2 z] [arc 1 x;arc 1 y;arc 3 z] in
  let reload=event "reload" [0] True [arc 1 x] [arc 0 x] in
  let serve=event "serve" [0] True [arc 3 x] [arc 2 x] in
  let model={places;variables=[|color;color;color|];events=[|consume;reload;serve|]} in
  let proof model=Colored_resource_liveness.prove_reset_pairs ~check:ignore ~timeout:2. model in
  assert(Option.is_some(proof model));
  assert(proof {model with events=[|consume;reload|]}=None);
  let impossible={consume with guard=Compare(Ne,x,x)} in
  assert(proof {model with events=[|impossible;reload;serve|]}=None);
  let changes_colors={consume with outputs=[arc 1 x;arc 1 x;arc 3 z]} in
  assert(proof {model with events=[|changes_colors;reload;serve|]}=None)

let () =
  let stock={name="stock";size=98;domain=Enumeration true}
  and quality={name="quality";size=392;domain=Enumeration true} in
  let variable sort v={sort;value=Variable v} in
  let x=variable stock 0 and y=variable stock 1 and z=variable stock 2
  and q=variable quality 3 in
  let tokens sort=List.init sort.size (fun rank->rank,1) in
  let places=[|place "stock" stock (tokens stock);place "waiting" quality (tokens quality)|] in
  let consume=event "consume" [0;1;2;3] (Compare(Gt,q,literal quality 294))
    [arc 0 x;arc 0 y;arc 0 z;arc 1 q] [] in
  let model={places;variables=[|stock;stock;stock;quality|];events=[|consume|]} in
  let plan=(Simulation.prepare model).(0) in
  let checks=ref 0 in
  let check ()=incr checks;assert(!checks<1000) in
  let env,marking=Option.get(Simulation.first_firing ~check model plan (Simulation.initial model)) in
  assert(env.(0)<>env.(1) && env.(0)<>env.(2) && env.(1)<>env.(2));
  assert(env.(3)>294);
  assert(Simulation.token_total marking 0=Z.of_int 95)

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

let () =
  let x=var 0 in
  let places=[|place "left" color [0,1];place "right" color [];place "sink" dot []|] in
  let go=event "go" [0] True [arc 0 x] [arc 1 x] in
  let back=event "back" [0] (Compare(Eq,x,literal color 0)) [arc 1 x] [arc 0 x] in
  let read=event "read" [0] True [arc 0 x] [arc 0 x] in
  let stop=event "stop" [0] True [arc 1 x] [arc 2 (literal dot 0)] in
  let dead=event "dead" [0] (Compare(Ne,x,x)) [arc 0 x] [arc 0 x] in
  let run events =
    let model={places;variables=[|color|];events} in
    let aggregate=Colored_input.aggregate ~check:ignore model (Simulation.initial model) in
    let expected=explore model Simulation.each_firing in
    let explicit_non_live=Array.find_mapi(fun index event->
      let rec close states =
        let next=List.fold_left(fun seen (origin,edges)->
          if List.mem origin seen ||
            not(Array.exists(List.exists(fun target->List.mem target seen))edges) then seen
          else origin::seen)states expected in
        if next=states then next else close next in
      let enabled=List.filter_map(fun (marking,edges)->
        if edges.(index)=[] then None else Some marking)expected in
      if List.length(close enabled)=List.length expected then None else Some event.id)events in
    let result,_=R.liveness ~check:ignore ~memory:(128*1024*1024)
      ~progress:(fun ~details:_ _->()) model aggregate in
    assert(result=explicit_non_live);
    result in
  assert(run [|go;back;read|]=None);
  assert(run [|go;back;read;stop|]=Some "go");
  assert(run [|go;back;read;dead|]=Some "dead")

let () =
  let sort={color with size=5} in
  let variables=List.init 7 Fun.id in
  let selectors=List.map(fun v->{sort;value=Variable v})variables in
  let guards=And(List.map(fun value->Compare(Eq,value,literal sort 0))selectors) in
  let transfer name src dst=event name variables guards
    (List.map(arc src)selectors) (List.map(arc dst)selectors) in
  let model={places=[|place "left" sort [0,7];place "right" sort []|];
    variables=Array.make 7 sort;events=[|transfer "send" 0 1;transfer "return" 1 0|]} in
  let aggregate=Colored_input.aggregate ~check:ignore model (Simulation.initial model) in
  let answer,details=R.liveness ~check:ignore ~memory:(128*1024*1024)
    ~progress:(fun ~details:_ _->()) model aggregate in
  assert(answer=None && List.assoc "symbolic_write_templates" details=`Int 2)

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
