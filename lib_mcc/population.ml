type group = { size : int; places : int array }

type t = {
  net : Petri.t;
  groups : group list;
  countable : bool;
  population_places : bool array;
  original : Petri.t;
  original_events : (string, Petri.transition list) Hashtbl.t;
}

(* Project local symmetric processes to aggregate token counts. Each
   transition reads and writes at most one private place, making enabling and
   firing exact under the sum projection. The one-token case is tracked
   separately for exact weighted counts of original markings. *)
let build ~check ?transition_labels (net:Petri.t) (families:Symmetry.family list) =
  let n=Array.length net.places in
  let family_of=Array.make n (-1) in
  let families=Array.of_list(List.filter(fun f->f.Symmetry.local)families) in
  let transition_labels=Option.value ~default:(Array.make(Array.length net.transitions) "")transition_labels in
  if Array.length transition_labels<>Array.length net.transitions then
    invalid_arg "Population.build: transition label length mismatch";
  let countable_families=Array.make(Array.length families)false in
  let eligible=Array.mapi(fun family f->
    Array.iter(Array.iter(fun p->family_of.(p)<-family))f.Symmetry.members;
    countable_families.(family)<-Array.for_all(fun places->
      Array.fold_left(fun sum p->Z.add sum net.places.(p).initial)Z.zero places
      |> Z.equal Z.one)f.members;
    true
  )families in
  Array.iter(fun (tr:Petri.transition)->
    check();
    let private_arcs arcs=List.filter(fun (p,_)->family_of.(p)>=0)arcs in
    let pre=private_arcs tr.pre and post=private_arcs tr.post in
    match pre,post with
    | [],[]->()
    | [p,w],[q,v] when family_of.(p)=family_of.(q) && Z.equal w Z.one && Z.equal v Z.one->()
    | [],[(q,w)] when Z.equal w Z.one->countable_families.(family_of.(q))<-false
    | [(p,w)],[] when Z.equal w Z.one->countable_families.(family_of.(p))<-false
    | _->List.iter(fun (p,_)->eligible.(family_of.(p))<-false;
        countable_families.(family_of.(p))<-false)(pre@post)
  )net.transitions;
  if not(Array.exists Fun.id eligible) then None else
  let representative=Array.init n Fun.id and initial=Petri.initial net in
  Array.iteri(fun family f->
    if eligible.(family) then
      Array.iteri(fun slot p->
        initial.(p)<-Z.zero;
        Array.iter(fun member->
          let original=member.(slot) in
          representative.(original)<-p;
          initial.(p)<-Z.add initial.(p) net.places.(original).initial
        )f.Symmetry.members
      )f.members.(0)
  )families;
  let index=Array.make n (-1) and next=ref 0 in
  let places=Array.to_list(Array.mapi(fun i (p:Petri.place)->
    if representative.(i)<>i then None else begin
      index.(i)<- !next;
      incr next;
      Some {p with initial=initial.(i)}
    end)net.places) |> List.filter_map Fun.id |> Array.of_list in
  let groups=Array.to_list(Array.mapi(fun family f->
    if not eligible.(family) then None else
    Some {size=Array.length f.Symmetry.members;places=Array.map (Array.get index) f.members.(0)}
  )families) |> List.filter_map Fun.id in
  let countable=Array.for_all Fun.id (Array.mapi(fun family accepted->
    not accepted || countable_families.(family))eligible) in
  let population_places=Array.make (Array.length places) false in
  List.iter(fun group->Array.iter(fun p->population_places.(p)<-true)group.places)groups;
  let original_events=Hashtbl.create (Array.length net.transitions) in
  let signatures=Hashtbl.create 32 in
  let transitions=Array.to_list(Array.mapi(fun ti (tr:Petri.transition)->
    check();
    let map arcs=List.map(fun (p,w)->index.(representative.(p)),w)arcs in
    let quotient=Petri.Arcs.transition tr.id (map tr.pre) (map tr.post) in
    if List.exists(fun p->population_places.(index.(representative.(p))))
         (Petri.Arcs.touched tr) then begin
      let signature=quotient.pre,quotient.post,transition_labels.(ti) in
      match Hashtbl.find_opt signatures signature with
      | Some id->
        Hashtbl.replace original_events id (tr::Hashtbl.find original_events id);
        None
      | None->
        Hashtbl.add signatures signature tr.id;
        Hashtbl.add original_events tr.id [tr];
        Some quotient
    end else begin
      Hashtbl.add original_events tr.id [tr];
      Some quotient
    end
  )net.transitions) |> List.filter_map Fun.id |> Array.of_list in
  (* Metadata such as NUPN describes the original places. *)
  Some {net={places;transitions;metadata=[]};groups;countable;population_places;original=net;original_events}

(* A population quotient preserves CTL when each fireability atom denotes a
   union of complete transition orbits. Then every quotient transition has
   an original witness at every marking in its orbit, and the quotient is a
   bisimulation for all propositions used by the formula. *)
let map_properties quotient input_properties =
  let members=Hashtbl.create (Array.length quotient.original.transitions) in
  Array.iter(fun (tr:Petri.transition)->Hashtbl.replace members tr.id ())quotient.original.transitions;
  let map_fireable ids =
    let selected=Hashtbl.create (List.length ids) in
    List.iter(fun id->Hashtbl.replace selected id ())ids;
    if not(Hashtbl.fold(fun id _ valid->valid && Hashtbl.mem members id)selected true)
    then None else
    let mapped=ref [] and closed=ref true in
    Hashtbl.iter(fun quotient_id originals->
      let count=List.fold_left(fun n (tr:Petri.transition)->
        if Hashtbl.mem selected tr.id then n+1 else n)0 originals in
      if count<>0 && count<>List.length originals then closed:=false
      else if count<>0 then mapped:=quotient_id::!mapped
    )quotient.original_events;
    if !closed then Some(List.sort_uniq String.compare !mapped) else None in
  let rec formula = function
    | Property.True->Some Property.True | Property.False->Some Property.False
    | Property.Deadlock->Some Property.Deadlock
    | Property.Fireable ids->Option.map(fun ids->Property.Fireable ids)(map_fireable ids)
    | Property.Le _->None
    | Property.Neg f->Option.map(fun f->Property.Neg f)(formula f)
    | Property.And fs->formulas (fun fs->Property.And fs) fs
    | Property.Or fs->formulas (fun fs->Property.Or fs) fs
    | Property.EX f->Option.map(fun f->Property.EX f)(formula f)
    | Property.AX f->Option.map(fun f->Property.AX f)(formula f)
    | Property.EF f->Option.map(fun f->Property.EF f)(formula f)
    | Property.AF f->Option.map(fun f->Property.AF f)(formula f)
    | Property.EG f->Option.map(fun f->Property.EG f)(formula f)
    | Property.AG f->Option.map(fun f->Property.AG f)(formula f)
    | Property.EU(a,b)->biformula (fun (a,b)->Property.EU(a,b)) a b
    | Property.AU(a,b)->biformula (fun (a,b)->Property.AU(a,b)) a b
  and formulas constructor fs =
    let rec loop acc = function
      | []->Some(constructor(List.rev acc))
      | f::rest->Option.bind (formula f) (fun f->loop (f::acc) rest) in
    loop [] fs
  and biformula constructor a b =
    Option.bind (formula a) (fun a->Option.map(fun b->constructor(a,b))(formula b)) in
  let rec map_list acc = function
    | []->Some(List.rev acc)
    | (property:Property.t)::rest->
      Option.bind(formula property.formula)(fun formula->
          map_list ({property with formula}::acc) rest) in
  map_list [] input_properties

(* Map LTL fireability labels through a population quotient. A transition atom
   is observable only when it denotes a union of complete quotient orbits. *)
let map_fireable_ids quotient ids =
  let members=Hashtbl.create(Array.length quotient.original.transitions) in
  Array.iter(fun (tr:Petri.transition)->Hashtbl.replace members tr.id ())quotient.original.transitions;
  let selected=Hashtbl.create(List.length ids) in
  List.iter(fun id->Hashtbl.replace selected id ())ids;
  if not(Hashtbl.fold(fun id _ valid->valid && Hashtbl.mem members id)selected true)
  then None else
  let mapped=ref [] and closed=ref true in
  Hashtbl.iter(fun quotient_id originals->
    let count=List.fold_left(fun n (tr:Petri.transition)->
      if Hashtbl.mem selected tr.id then n+1 else n)0 originals in
    if count<>0 && count<>List.length originals then closed:=false
    else if count<>0 then mapped:=quotient_id::!mapped
  )quotient.original_events;
  if !closed then Some(List.sort_uniq String.compare !mapped) else None

let ltl_properties_preserved quotient path =
  let rec supported node =
    match Xml.tag node with
    | "id" | "description" -> true
    | "is-fireable" ->
      let ids=List.map(fun node->if Xml.tag node<>"transition" then raise Exit;Xml.text node)(Xml.elements node) in
      Option.is_some(map_fireable_ids quotient ids)
    | "true" | "false" | "deadlock" | "all-paths" | "negation" | "conjunction"
    | "disjunction" | "implication" | "equivalence" | "exclusive-disjunction"
    | "globally" | "finally" | "next" | "until" | "before" | "reach" | "formula" | "property"
    | "property-set" -> List.for_all supported (Xml.elements node)
    | _ -> false in
  try
    let root=Xml.load path in
    Xml.tag root="property-set" && List.for_all supported (Xml.elements root)
  with _->false

let map_ltl_automata quotient json =
  let map_atom = function
    | `List[`String "fireable";`List ids] ->
      Option.map(fun ids->`List[`String "fireable";`List(List.map(fun id->`String id)ids)])
        (map_fireable_ids quotient (List.map Yojson.Safe.Util.to_string ids))
    | (`List[`String "true"] | `List[`String "false"] | `List[`String "deadlock"]) as atom -> Some atom
    | _ -> None in
  let map_query = function
    | `Assoc fields ->
      (match List.assoc_opt "atoms" fields with
       | Some(`List atoms)->
         let rec loop acc = function
           | []->Some(`Assoc(List.map(fun(k,v)->if k="atoms" then k,`List(List.rev acc) else k,v)fields))
           | atom::rest->Option.bind(map_atom atom)(fun atom->loop(atom::acc)rest) in
         loop [] atoms
       | _->None)
    | _->None in
  match json with
  | `Assoc fields ->
    (match List.assoc_opt "automata" fields with
     | Some(`List queries)->
       let rec loop acc = function
         | []->Some(`Assoc(List.map(fun(k,v)->if k="automata" then k,`List(List.rev acc)else k,v)fields))
         | query::rest->Option.bind(map_query query)(fun query->loop(query::acc)rest) in
       loop [] queries
     | _->None)
  | _->None

(* Compose two certified quotients while retaining original transition
   witnesses, so formulas and traces still refer to the source net. *)
let compose first second =
  let final_places=Hashtbl.create(Array.length second.net.places) in
  Array.iteri(fun i (p:Petri.place)->Hashtbl.add final_places p.id i)second.net.places;
  let remap_first i=Hashtbl.find_opt final_places first.net.places.(i).id in
  let groups=List.filter_map(fun (g:group)->
    let places=Array.map remap_first g.places in
    if Array.exists Option.is_none places then None
    else Some {g with places=Array.map Option.get places}) first.groups @ second.groups in
  let population_places=Array.make(Array.length second.net.places)false in
  List.iter(fun (g:group)->Array.iter(fun p->population_places.(p)<-true)g.places)groups;
  let original_events=Hashtbl.create(Hashtbl.length second.original_events) in
  Hashtbl.iter(fun final_id intermediates->
    let originals=List.concat_map(fun (tr:Petri.transition)->
      match Hashtbl.find_opt first.original_events tr.id with Some ts->ts | None->[tr])intermediates in
    Hashtbl.replace original_events final_id originals)second.original_events;
  Some {net=second.net;groups;countable=first.countable && second.countable;
    population_places;original=first.original;original_events}

let lift ~check quotient transitions =
  let initial=Petri.initial quotient.original in
  let _,events,markings=List.fold_left(fun (marking,events,markings) id->
    check();
    match List.find_opt(fun tr->Petri.enabled tr marking)(Hashtbl.find quotient.original_events id) with
    | None->Status.fail Internal_error "population firing has no original witness"
    | Some tr->
      let next=Petri.fire tr marking in
      next,tr.id::events,next::markings
  )(initial,[],[initial])transitions in
  List.rev events,List.rev markings

module Count(B:Robdds.Intf.S with type var=int) = struct
  open B

  (* A histogram (n1,...,nk) stands for N!/(n1!...nk!) labelled
     markings. Initial marking invariance makes each reachable orbit
     reachable in full. Split only on population coordinates; the ordinary
     count at each leaf accounts for all remaining places symbolically. *)
  let create ~check quotient ~coordinate ~count =
    let groups=List.map(fun group->
      group.size,List.init (Array.length group.places-1)(fun slot->
        Array.init(group.size+1)(fun n->lazy(coordinate group.places.(slot) n)))
    )quotient.groups in
    let rec visit groups set =
      if equals set f then Z.zero else
      match groups with
      | []->count set
      | (size,coordinates)::rest->slots rest size coordinates set
    and slots rest remaining coordinates set =
      if equals set f then Z.zero else
      match coordinates with
      | []->visit rest set
      | coordinate::tail->
        let sum=ref Z.zero and choose=ref Z.one in
        for n=0 to remaining do
          check();
          let subset=set &&& Lazy.force coordinate.(n) in
          sum:=Z.add !sum (Z.mul !choose (slots rest (remaining-n) tail subset));
          if n<remaining then
            choose:=Z.divexact (Z.mul !choose (Z.of_int(remaining-n))) (Z.of_int(n+1))
        done;
        !sum in
    visit groups
end
