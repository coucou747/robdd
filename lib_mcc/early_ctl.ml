open Property
open Early_common

let ctl_lassos ~check ~deadline (net:Petri.t) (properties:Property.t list) publish =
  let rec goals acc = function
    | EG predicate when marking_predicate predicate->predicate::acc
    | Neg f->goals acc f
    | And fs | Or fs->List.fold_left goals acc fs
    | _->acc in
  let rec size = function
    | Neg f->1+size f
    | And fs | Or fs->List.fold_left(fun n f->n+size f)1 fs
    | _->1 in
  let targets=List.fold_left(fun xs (p:Property.t)->goals xs p.formula)[] properties
    |> List.sort_uniq compare
    |> List.stable_sort (fun a b->Int.compare (size a) (size b)) in
  let known=Hashtbl.create 8 in
  let initial=Petri.initial net in
  let transitions=Array.copy net.transitions in
  Array.sort(fun (a:Petri.transition) b->String.compare a.id b.id)transitions;
  let key marking =
    let tokens=ref [] in
    Array.iteri(fun i n->if Z.sign n<>0 then tokens:=(i,n)::!tokens)marking;
    !tokens in
  let find ~check holds =
    let exception Found of Petri.transition list * int in
    let expense=ref 0 in
    let attempt limit =
      let active=Hashtbl.create limit and visited=Hashtbl.create 128 in
      let rec explore remaining depth marking path =
        check();
        let k=key marking in
        match Hashtbl.find_opt active k with
        | Some loop->raise(Found(List.rev path,loop))
        | None->
          if remaining>0 && !expense<20_000 &&
            Option.value ~default:0 (Hashtbl.find_opt visited k)<remaining then begin
            incr expense;Hashtbl.add active k depth;
            Array.iter(fun tr->
              check();
              if Petri.enabled tr marking then begin
                let next=Petri.fire tr marking in
                if holds next then explore (remaining-1) (depth+1) next (tr::path)
              end)transitions;
            Hashtbl.remove active k;Hashtbl.replace visited k remaining
          end in
      explore limit 0 initial [] in
    if not(holds initial) then None else
    try List.iter attempt [16;64;128];None with Found(path,loop)->
      let start=ref initial and final=ref initial in
      List.iteri(fun i tr->
        check();
        if i=loop then start:= !final;
        if not(Petri.enabled tr !final) then Status.fail Internal_error "invalid CTL lasso firing";
        final:=Petri.fire tr !final;
        if not(holds !final) then Status.fail Internal_error "invalid CTL lasso label")path;
      if loop>=List.length path || !final<> !start then Status.fail Internal_error "invalid CTL lasso cycle";
      Some(List.map(fun (tr:Petri.transition)->tr.id)path,loop) in
  let rec evaluate = function
    | True->Some(true,[]) | False->Some(false,[])
    | EG predicate->Option.map(fun proof->true,[proof]) (Hashtbl.find_opt known predicate)
    | Neg f->Option.map(fun (value,proof)->not value,proof)(evaluate f)
    | And fs->combine ~absorbing:false fs
    | Or fs->combine ~absorbing:true fs
    | _->None
  and combine ~absorbing fs =
    let values=List.map evaluate fs in
    match List.find_map(function Some(value,proof) when value=absorbing->Some proof | _->None)values with
    | Some proof->Some(absorbing,proof)
    | None when List.mem None values->None
    | None->Some(not absorbing,List.concat_map(fun v->snd(Option.get v))values) in
  List.iteri(fun i predicate->
    let now=Unix.gettimeofday() in
    let until=min deadline (now+.max 0.5 ((deadline-.now)/.float(List.length targets-i))) in
    let check_local ()=check();if Unix.gettimeofday()>=until then raise Budget in
    let proof=try find ~check:check_local (concrete_predicate ~check:check_local net predicate)
      with Budget->None in
    Option.iter(fun proof->
      Hashtbl.replace known predicate proof;
      List.iter(fun (p:Property.t)->Option.iter(fun (answer,proofs)->publish p.id answer proofs)
        (evaluate p.formula))properties)proof)targets

let ctl_prefix ~check ~deadline (net:Petri.t) =
  let capacity=max 1 (min 1024 (131_072/max 1 (Array.length net.places))) in
  let initial=Petri.initial net in
  let markings=Array.make capacity initial and successors=Array.make capacity []
  and complete=Array.make capacity false in
  let seen=Hashtbl.create capacity and pending=Queue.create () in
  let add marking =
    match Hashtbl.find_opt seen marking with
    | Some id->Some id
    | None->
      let id=Hashtbl.length seen in
      if id>=capacity then None else begin
        Hashtbl.add seen marking id;markings.(id)<-marking;Queue.add id pending;Some id
      end in
  ignore(add initial);
  let exception Prefix_budget in
  (try while not(Queue.is_empty pending) do
     let state=Queue.take pending in
     let marking=markings.(state) and closed=ref true in
     Array.iter(fun tr->
       check();
       if Unix.gettimeofday()>=deadline then raise Prefix_budget;
       if Petri.enabled tr marking then
         match add(Petri.fire tr marking) with
         | Some target->successors.(state)<-target::successors.(state)
         | None->closed:=false)net.transitions;
     complete.(state)<- !closed
   done with Prefix_budget->());
  let n=Hashtbl.length seen in
  let compile=Property.concrete_predicate ~check net in
  let predicates=Hashtbl.create 16 in
  let atom i formula =
    let holds=match Hashtbl.find_opt predicates formula with
      | Some holds->holds
      | None->
        let holds=match formula with
          | Property.Deadlock->fun marking->not(Array.exists(fun tr->check();Petri.enabled tr marking)net.transitions)
          | _->compile formula in
        Hashtbl.add predicates formula holds;holds in
    Some(holds markings.(i)) in
  Explicit_ctl.make_prefix ~check ~successors:(Array.sub successors 0 n)
    ~complete:(Array.sub complete 0 n) ~atom

(* [step] requires a genuine firing between the initial marking and the
   witness. In the other direction, a globally impossible target refutes
   the request regardless of the initial marking's outgoing firings. *)
let target formula =
  let rec request step = function
    | EF f when marking_predicate f->Some(f,true,step)
    | AG f when not step && marking_predicate f->
      Some(Neg f,false,false)
    | EX(EF _ as f) when not step->request true f
    | Neg f when not step->Option.map(fun (goal,answer,step)->goal,not answer,step)(request false f)
    | _->None in
  request false formula

(* Distance to a Boolean fireability goal. Score how many tokens are
   missing from guards, or would have to move to disable a guard. This
   only guides choices among actual enabled firings. *)
let combine_answers decisive values =
  if List.mem (Some decisive) values then Some decisive
  else if List.mem None values then None
  else Some(not decisive)

let observer ~check ~compile ~publish properties =
  let locals=Hashtbl.create 32 and proofs=Hashtbl.create 32 in
  let rec local f =
    match Hashtbl.find_opt locals f with
    | Some rule->rule
    | None->
      let rule=match f with
        | True | False | Fireable _ | Le _->
          let holds=compile f in fun marking->Some(holds marking)
        | Neg child->let rule=local child in fun marking->Option.map not (rule marking)
        | And children->local_boolean false children
        | Or children->local_boolean true children
        | EF child | AF child->
          let rule=local child in fun marking->if rule marking=Some true then Some true else None
        | AG child | EG child->
          let rule=local child in fun marking->if rule marking=Some false then Some false else None
        | EU(left,right) | AU(left,right)->
          let left=local left and right=local right in
          (fun marking->match right marking with
           | Some true->Some true
           | Some false when left marking=Some false->Some false
           | _->None)
        | Deadlock | EX _ | AX _->fun _->None in
      Hashtbl.add locals f rule;rule
  and local_boolean decisive children =
    let rules=List.map local children in
    fun marking->combine_answers decisive (List.map(fun rule->rule marking)rules) in
  let rec root f =
    match Hashtbl.find_opt proofs f with
    | Some rule->rule
    | None->
      let check_at_marking=local f in
      let update=match f with
        | Neg child->
          let rule=root child in fun depth marking->Option.map not (rule depth marking)
        | And children->root_boolean false children
        | Or children->root_boolean true children
        | EF child | EX(EF child)->
          let needs_step=match f with EX _->true | _->false in
          let rule=local child in
          fun depth marking->
            if (not needs_step || depth>0) && rule marking=Some true then Some true else None
        | AG child->
          let rule=local child in
          fun _ marking->if rule marking=Some false then Some false else None
        | _->fun _ _->None in
      let certified=ref None in
      let rule depth marking =
        match !certified with
        | Some _ as verdict->verdict
        | None->
          let verdict=if depth=0 then match check_at_marking marking with
            | Some _ as verdict->verdict
            | None->update depth marking
          else update depth marking in
          certified:=verdict;verdict in
      Hashtbl.add proofs f rule;rule
  and root_boolean decisive children =
    let rules=List.map root children in
    fun depth marking->combine_answers decisive (List.map(fun rule->rule depth marking)rules) in
  let pending=ref(List.map(fun (p:Property.t)->p.id,root p.formula)properties) in
  let observe depth marking path =
    pending:=List.filter(fun (id,rule)->
      check();
      match rule depth marking with
      | Some answer->publish id answer path;false
      | None->true)!pending in
  observe,(fun()-> !pending=[])

