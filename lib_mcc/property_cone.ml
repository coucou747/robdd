(* For EF/AG of a marking predicate a closed cone is exact. Every visible
   writer is retained with its complete guard, so finite projected paths
   lift one firing at a time. Dropped firings only stutter on the cone. *)
type t = {
  net : Petri.t;
  writers : int list array;
  transition_index : (string,int) Hashtbl.t;
}

let create ~check (net:Petri.t) =
  let writers=Array.make (Array.length net.places) [] in
  let transition_index=Hashtbl.create (Array.length net.transitions) in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    Hashtbl.add transition_index tr.id i;
    List.iter(fun (p,_)->writers.(p)<-i::writers.(p))tr.delta
  )net.transitions;
  {net;writers;transition_index}

(* A common backward dependency cone makes per-property workers rebuild most
   of the same symbolics. This is a scheduling heuristic, not a CTL reduction. *)
let share_context ~check net (properties:Property.t list) =
  let analysis=create ~check net in
  let scope (property:Property.t) =
    Option.map(fun places->
      let seen=Hashtbl.create 32 and selected=Hashtbl.create 64 in
      let pending=Queue.create() in
      let add p=if not(Hashtbl.mem seen p) then begin
        Hashtbl.add seen p ();Queue.add p pending
      end in
      List.iter add places;
      while not(Queue.is_empty pending) do
        check();
        List.iter(fun event->
          if not(Hashtbl.mem selected event) then begin
            Hashtbl.add selected event ();
            List.iter(fun (p,_)->add p)net.Petri.transitions.(event).pre
          end)analysis.writers.(Queue.take pending)
      done;
      selected)(Ltl_structure.affected_places ~ctl:true ~check net [property.formula]) in
  match properties with
  | first::(_::_ as rest)->
    Option.fold ~none:false ~some:(fun first_scope->
      let first_size=Hashtbl.length first_scope in
      first_size>0 && List.for_all(fun property->
        Option.fold ~none:false ~some:(fun other->
          let overlap=Hashtbl.fold(fun event () n->
            if Hashtbl.mem first_scope event then n+1 else n)other 0 in
          4*overlap>=3*max first_size (Hashtbl.length other))(scope property))rest)(scope first)
  | _->false

let support ~check analysis formula =
  let open Property in
  let rec named acc = function
    | Fireable ids->List.fold_left(fun acc id->Hashtbl.find analysis.transition_index id::acc)acc ids
    | Neg f->named acc f
    | And fs | Or fs->List.fold_left named acc fs
    | _->acc in
  match Ltl_structure.affected_places ~check analysis.net [formula] with
  | None->None
  | Some places->
    let active=Hashtbl.create 32 and selected=Hashtbl.create 32 in
    let pending=Queue.create() in
    let exception Too_large in
    let add p=
      if not(Hashtbl.mem active p) then begin
        if Hashtbl.length active>=96 then raise Too_large;
        Hashtbl.add active p ();Queue.add p pending
      end in
    let select event=
      if not(Hashtbl.mem selected event) then begin
        if Hashtbl.length selected>=2_048 then raise Too_large;
        Hashtbl.add selected event ();
        List.iter(fun (p,_)->add p)analysis.net.transitions.(event).pre
      end in
    try
      List.iter add places;
      List.iter select (named [] formula);
      while not(Queue.is_empty pending) do
        check();List.iter select analysis.writers.(Queue.take pending)
      done;
      let place_count=Array.length analysis.net.places
      and event_count=Array.length analysis.net.transitions in
      if Hashtbl.length active*2>place_count && Hashtbl.length selected*2>event_count
      then None else
      let sorted items=Hashtbl.to_seq_keys items |> List.of_seq |> List.sort Int.compare in
      Some(sorted active,sorted selected)
    with Too_large->None

let project analysis (places,events) =
  let index=Hashtbl.create (List.length places) in
  List.iteri(fun i p->Hashtbl.add index p i)places;
  let arcs=List.filter_map(fun (p,w)->Option.map(fun i->i,w)(Hashtbl.find_opt index p)) in
  let transitions=List.map(fun i->
    let tr=analysis.net.transitions.(i) in
    Petri.Arcs.transition tr.id (arcs tr.pre) (arcs tr.post))events |> Array.of_list in
  Petri.{places=List.map(Array.get analysis.net.places)places |> Array.of_list;transitions;metadata=[]}

(* In an overapproximation, retained guards can be added incrementally.
   Prefer bounded places used by the largest number of visible writers. *)
let refine ~check ~bounds analysis places =
  let votes=Hashtbl.create 32 and visited=Hashtbl.create 64 in
  List.iter(fun p->List.iter(fun event->
    check();
    if not(Hashtbl.mem visited event) then begin
      Hashtbl.add visited event ();
      List.iter(fun (q,_)->
        if Option.is_some bounds.(q) && not(List.mem q places) then
          let n=Option.value ~default:0 (Hashtbl.find_opt votes q) in
          Hashtbl.replace votes q (n+1)
      )analysis.net.transitions.(event).pre
    end)analysis.writers.(p))places;
  let additional=Hashtbl.to_seq votes |> List.of_seq
    |> List.map(fun (place,n)->(-n,place)) |> List.sort compare
    |> List.take (min 4 (max 0 (24-List.length places))) |> List.map snd in
  if additional=[] then None else Some(List.sort Int.compare (places@additional))
