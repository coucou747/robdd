open Colored_pnml
open Model

type swap = {
  sort : string;
  places : (int * (int -> int)) list;
  variables : (int * (int -> int)) list;
}

exception Exhausted

let detect ~check (model:t) =
  let rec leaves acc sort = match sort.domain with
    | Enumeration _ when sort.size>1 && sort.size<=16->sort::acc
    | Product fields->Array.fold_left leaves acc fields
    | _->acc in
  let sorts=Array.fold_left(fun xs (place:place)->leaves xs place.sort)[]model.places
    |>List.sort_uniq(fun a b->String.compare a.name b.name) in
  let rec contains name sort =
    sort.name=name || match sort.domain with
    | Product fields->Array.exists(contains name)fields
    | _->false in
  let certify name a b =
    let rec rename sort rank =
      if sort.name=name then (if rank=a then b else if rank=b then a else rank)
      else match sort.domain with
      | Product fields when contains name sort->
        let ranks=decode fields rank in
        Array.fold_left (fun (i,code) field->i+1,code*field.size+rename field ranks.(i)) (0,0) fields |>snd
      | _->rank in
    let rec expression (expr:expression) =
      check();
      if not(contains name expr.sort) then true else
      match expr.value with
      | Constant rank->rename expr.sort rank=rank
      | Subset ranks->List.sort Int.compare ranks=List.sort Int.compare(List.map(rename expr.sort)ranks)
      | Variable _ | All->true
      | Shift _->false
      | Tuple fields->Array.for_all expression fields
      | Alternatives xs->List.for_all expression xs in
    let rec inscription = function
      | Number(_,expr)->expression expr
      | Add xs->List.for_all inscription xs
      | Subtract(left,right)->inscription left && List.for_all inscription right in
    let rec guard = function
      | True->true
      | And xs | Or xs->List.for_all guard xs
      | Compare(op,left,right)->
        if not(contains name left.sort || contains name right.sort) then true
        else (op=Eq || op=Ne) && left.sort=right.sort && expression left && expression right in
    if not(Array.for_all(fun (event:event)->
        check();
        guard event.guard && List.for_all(fun arc->inscription arc.inscription)(event.inputs@event.outputs)
      )model.events) then None
    else if not(Array.for_all(fun (p:place)->
        check();
        Int_map.for_all(fun rank n->
          check();
          match Int_map.find_opt (rename p.sort rank) p.initial with
          | Some m->Z.equal n m | None->false)p.initial
      )model.places) then None
    else
      let places=Array.to_list(Array.mapi(fun i (p:place)->
        if contains name p.sort then Some(i,rename p.sort) else None)model.places)|>List.filter_map Fun.id in
      let variables=Array.to_list(Array.mapi(fun i sort->
        if contains name sort then Some(i,rename sort) else None)model.variables)|>List.filter_map Fun.id in
      Some {sort=name;places;variables} in
  List.concat_map(fun sort->
    let rec swaps out a b =
      if a>=sort.size then List.rev out
      else if b>=sort.size then swaps out (a+1) (a+2)
      else
        let out=match certify sort.name a b with Some swap->swap::out | None->out in
        swaps out a (b+1) in
    swaps [] 0 1)sorts

let lower_binding env swap =
  List.find_map(fun (v,rename)->
    if env.(v)<0 then None else
    let order=Int.compare (rename env.(v)) env.(v) in
    if order=0 then None else Some(order<0))swap.variables=Some true

let stabilizes (marking:Simulation.marking) swap =
  List.for_all(fun (i,rename)->
    let bag=marking.bags.(i) in
    Int_map.for_all(fun rank n->
      match Int_map.find_opt (rename rank) bag with Some m->Z.equal m n | None->false)bag)swap.places

let normalize ~check swaps marking =
  let rec lower steps (marking:Simulation.marking) =
    if steps=0 then marking else
    let next=List.find_map(fun swap->
      check();
      let rec compare bags = function
        | []->None
        | (i,rename)::rest->
          let bag=marking.bags.(i) in
          let renamed=Int_map.fold(fun rank n out->Int_map.add (rename rank) n out)bag Int_map.empty in
          let order=Int_map.compare Z.compare renamed bag in
          if order>0 then None
          else if order=0 then compare bags rest
          else begin
            let bags=Array.copy bags in
            bags.(i)<-renamed;
            List.iter(fun (j,rename)->
              bags.(j)<-Int_map.fold(fun rank n out->Int_map.add (rename rank) n out)marking.bags.(j) Int_map.empty)rest;
            Some(Simulation.of_bags bags)
          end in
      compare marking.bags swap.places)swaps in
    match next with None->marking | Some m->lower (steps-1) m in
  lower 12 marking

(* Even a partial normal form lies in the same certified orbit. Every
   representative still enumerates all successor orbits, and these queries
   observe only total tokens across the colors of each place. *)
let upper_bounds ~check ~deadline ~progress (model:t) requests =
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Exhausted in
  try
    let swaps=detect ~check model in
    if swaps=[] then None else
    let groups=List.map(fun swap->swap.sort)swaps |>List.sort_uniq String.compare in
    let plans=Simulation.prepare ~check model in
    let seen=Simulation.States.create 256 and queue=Queue.create () in
    let maxima=Array.make (List.length requests) Z.zero in
    let expanded=ref 0 and pruned=ref 0 and firings=ref 0 and stored_entries=ref 0
    and sampled=ref 0. in
    let report step=
      progress ~details:["color_sorts",`List(List.map(fun id->`String id)groups);
        "certified_swaps",`Int(List.length swaps);"orbits",`Int(Simulation.States.length seen);
        "expanded",`Int !expanded;"representative_firings",`Int !firings;
        "discarded_bindings",`Int !pruned] step in
    let lookup=Hashtbl.create (Array.length model.places) in
    Array.iteri(fun i (p:place)->Hashtbl.add lookup p.id i)model.places;
    let place id=match Hashtbl.find_opt lookup id with
      | Some i->i | None->Status.fail Invalid_input ("unknown colored place "^id) in
    let requests=Array.of_list(List.map(fun (id,ps)->id,List.map place ps)requests) in
    let add marking =
      let key=normalize ~check swaps marking in
      if not(Simulation.States.mem seen key) then begin
        let n=Simulation.States.length seen in
        stored_entries:=Array.fold_left(fun n bag->n+1+Int_map.cardinal bag) !stored_entries key.bags;
        if n>=32_768 || !stored_entries>2_000_000 then raise Exhausted;
        Simulation.States.add seen key n;Queue.push key queue;
        Array.iteri(fun i (_,places)->
          let total=List.fold_left(fun sum p->Z.add sum (Simulation.token_total key p))Z.zero places in
          maxima.(i)<-Z.max maxima.(i)total)requests
      end in
    (try
       report "certified";
       add (Simulation.initial model);
       while not(Queue.is_empty queue) do
         check();
         let marking=Queue.pop queue in
         let stable=List.filter(fun swap->check();stabilizes marking swap)swaps in
         let accept env =
           if List.exists(lower_binding env)stable then (incr pruned;false) else true in
         Array.iter(fun plan->
           check();Simulation.each_projected_matching_firing ~accept ~check model plan marking
             (fun _ successor->incr firings;add successor))plans;
         incr expanded;
         let now=Unix.gettimeofday() in
         if now>= !sampled+.1.0 then begin sampled:=now;report "explore" end
       done;
       report "complete";
       Some(Array.to_list(Array.mapi(fun i (id,_)->id,maxima.(i))requests))
     with Exhausted->report "budget";None)
  with Exhausted | Unsupported _->None
