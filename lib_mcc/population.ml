type group = { size : int; places : int array }

type t = {
  net : Petri.t;
  groups : group list;
  countable : bool;
  population_places : bool array;
  original : Petri.t;
  place_image : int array;
  fiber_sizes : int array;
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
  let place_image=Array.map (Array.get index) representative in
  let fiber_sizes=Array.make (Array.length places) 0 in
  Array.iter(fun p->fiber_sizes.(p)<-fiber_sizes.(p)+1)place_image;
  Some {net={places;transitions;metadata=[]};groups;countable;population_places;
        original=net;place_image;fiber_sizes;original_events}

(* A population quotient preserves CTL when each fireability atom denotes a
   union of complete transition orbits. Then every quotient transition has
   an original witness at every marking in its orbit, and the quotient is a
   bisimulation for all propositions used by the formula. *)
let formula_mapper ~check quotient =
  let members=lazy(let table=Hashtbl.create (Array.length quotient.original.transitions) in
    Array.iter(fun (tr:Petri.transition)->check();Hashtbl.replace table tr.id ())quotient.original.transitions;
    table) in
  let map_fireable ids =
    let selected=Hashtbl.create (List.length ids) in
    List.iter(fun id->check();Hashtbl.replace selected id ())ids;
    if not(Hashtbl.fold(fun id _ valid->valid && Hashtbl.mem (Lazy.force members) id)selected true)
    then None else
    let mapped=ref [] and closed=ref true in
    Hashtbl.iter(fun quotient_id originals->
      check();
      let count=List.fold_left(fun n (tr:Petri.transition)->
        if Hashtbl.mem selected tr.id then n+1 else n)0 originals in
      if count<>0 && count<>List.length originals then closed:=false
      else if count<>0 then mapped:=quotient_id::!mapped
    )quotient.original_events;
    if !closed then Some(List.sort_uniq String.compare !mapped) else None in
  let original_place=Property.place_lookup quotient.original in
  let map_comparison left right =
    Option.bind (Property.linear ~check original_place left right) (fun (constant,terms)->
      let coefficients=Hashtbl.create 8 in
      let exception Distinguishes_members in
      try
        List.iter(fun (source,weight)->
          let target=quotient.place_image.(source) in
          match Hashtbl.find_opt coefficients target with
          | None->Hashtbl.add coefficients target (weight,1)
          | Some(previous,n) when Z.equal previous weight->
            Hashtbl.replace coefficients target (weight,n+1)
          | Some _->raise Distinguishes_members)terms;
        let positive,negative=Hashtbl.fold(fun p (weight,n) (positive,negative)->
          if n<>quotient.fiber_sizes.(p) then raise Distinguishes_members;
          let id=quotient.net.places.(p).id in
          let tokens=List.init (Z.to_int(Z.abs weight)) (fun _->id) in
          if Z.sign weight>0 then tokens@positive,negative
          else positive,tokens@negative)coefficients ([],[]) in
        Some(Property.Le(Property.Sum [Property.Constant constant;Property.Tokens positive],
                         Property.Tokens negative))
      with Distinguishes_members->None) in
  let rec formula = function
    | Property.True->Some Property.True | Property.False->Some Property.False
    | Property.Deadlock->Some Property.Deadlock
    | Property.Fireable ids->Option.map(fun ids->Property.Fireable ids)(map_fireable ids)
    | Property.Le(a,b)->map_comparison a b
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
  formula

let map_properties ?(check=ignore) quotient input_properties =
  let formula=formula_mapper ~check quotient in
  let rec map_list acc = function
    | []->Some(List.rev acc)
    | (property:Property.t)::rest->
      Option.bind(formula property.formula)(fun formula->
          map_list ({property with formula}::acc) rest) in
  map_list [] input_properties

let map_bounds ~check quotient bounds =
  if bounds=[] then [] else
  let place=Property.place_lookup quotient.original in
  let totals=Array.make (Array.length quotient.net.places) (Z.zero,0) in
  List.iter(fun (id,bound)->
    check();
    let p=quotient.place_image.(place id) in
    let total,n=totals.(p) in
    totals.(p)<-Z.add total bound,n+1)bounds;
  Array.to_list(Array.mapi(fun p (total,n)->
    if n=quotient.fiber_sizes.(p) then Some(quotient.net.places.(p).id,total)
    else None)totals) |> List.filter_map Fun.id

let map_predicates ~check quotient predicates =
  List.filter_map (formula_mapper ~check quotient) predicates

(* A family of local one-token moves gives an exact P/T quotient. Verify
   the swappable blocks on the original incidence and reject any transition
   that synchronizes two members or moves a token between members. *)
let ctl_quotients ~check ?transition_labels (net:Petri.t) =
  let observed=Array.make (Array.length net.places) false in
  let candidates=Symmetry.detect_all_coupled ~check ?transition_labels ~observed net
    |>Symmetry.verify_population_families ~check net in
  List.filter_map(fun (family:Symmetry.family)->
    let owner=Array.make (Array.length net.places) (-1) in
    Array.iteri(fun i->Array.iter(fun p->owner.(p)<-i))family.members;
    let local=Array.for_all(fun (tr:Petri.transition)->
      check();
      match List.filter(fun p->owner.(p)>=0)(Petri.Arcs.touched tr) with
      | []->true
      | p::rest->List.for_all(fun q->owner.(p)=owner.(q))rest)net.transitions in
    if local then build ~check net [{family with local=true}] else None)candidates
  |>List.sort(fun a b->
    Int.compare (Array.length a.net.transitions) (Array.length b.net.transitions))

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
  let place_image=Array.map (Array.get second.place_image) first.place_image in
  let fiber_sizes=Array.make (Array.length second.net.places) 0 in
  Array.iter(fun p->fiber_sizes.(p)<-fiber_sizes.(p)+1)place_image;
  Some {net=second.net;groups;countable=first.countable && second.countable;
    population_places;original=first.original;place_image;fiber_sizes;original_events}

let ctl_plan ~check ?(cardinality=false) (net:Petri.t) properties =
  let rec fireability sets = function
    | Property.Fireable ids->List.sort_uniq String.compare ids::sets
    | Neg f | EX f | AX f | EF f | AF f | EG f | AG f->fireability sets f
    | And fs | Or fs->List.fold_left fireability sets fs
    | EU(a,b) | AU(a,b)->fireability (fireability sets a) b
    | True | False | Deadlock | Le _->sets in
  let observations (p:Property.t) = fireability [] p.formula |> List.sort_uniq compare in
  let rec comparisons sets = function
    | Property.Le(a,b)->(a,b)::sets
    | Neg f | EX f | AX f | EF f | AF f | EG f | AG f->comparisons sets f
    | And fs | Or fs->List.fold_left comparisons sets fs
    | EU(a,b) | AU(a,b)->comparisons (comparisons sets a) b
    | True | False | Deadlock | Fireable _->sets in
  let local=lazy(Symmetry.detect_local ~check net |> Symmetry.verify_population_families ~check net) in
  let cardinality_quotient atoms =
    let place=Property.place_lookup net in
    let weights=Array.make (Array.length net.places) [] in
    List.iter(fun (a,b)->
      match Property.linear ~check place a b with
      | None->()
      | Some(_,terms)->
        let coefficients=Hashtbl.create (List.length terms) in
        List.iter(fun (p,w)->Hashtbl.add coefficients p w)terms;
        Array.iteri(fun p old->
          check();
          weights.(p)<-Option.value ~default:Z.zero (Hashtbl.find_opt coefficients p)::old)weights
    )atoms;
    let families=List.concat_map(fun (family:Symmetry.family)->
      let parts=Hashtbl.create (Array.length family.members) in
      Array.iter(fun member->
        check();
        let key=Array.to_list(Array.map (Array.get weights)member) in
        let previous=Option.value ~default:[] (Hashtbl.find_opt parts key) in
        Hashtbl.replace parts key (member::previous))family.members;
      Hashtbl.to_seq_values parts |> Seq.filter_map(function
        | _::_::_ as members->Some {family with members=Array.of_list(List.rev members)}
        | _->None) |> List.of_seq
    )(Lazy.force local) in
    build ~check net families in
  let labels net observations =
    let masks=Hashtbl.create 32 in
    List.iteri(fun i ids->List.iter(fun id->
      let previous=Option.value ~default:[] (Hashtbl.find_opt masks id) in
      Hashtbl.replace masks id (i::previous))ids)observations;
    let classes=Hashtbl.create 16 in
    Array.map(fun (tr:Petri.transition)->
      check();
      let mask=Option.value ~default:[] (Hashtbl.find_opt masks tr.id) in
      match Hashtbl.find_opt classes mask with
      | Some label->label
      | None->let label=string_of_int(Hashtbl.length classes) in Hashtbl.add classes mask label;label
    )net.Petri.transitions in
  let rec best remaining source property previous =
    if remaining=0 then previous else
    let transition_labels=labels source (observations property) in
    let candidates=ctl_quotients ~check ~transition_labels source
      |> List.filter_map(fun q->match map_properties ~check q [property] with
        | Some [mapped]->Some(q,mapped)
        | _->None) |> List.take 3 in
    let size q=Array.length q.net.transitions,Array.length q.net.places in
    List.fold_left(fun selected (q,mapped)->
      let combined=match previous with None->Some q | Some(first,_)->compose first q in
      let candidate=best (remaining-1) q.net mapped (Option.map(fun combined->combined,mapped)combined) in
      match selected,candidate with
      | None,Some _->candidate
      | Some (a,_),Some (b,_) when size b<size a->candidate
      | _->selected)previous candidates in
  let cache=Hashtbl.create 16 in
  let groups=Hashtbl.create 16 and order=ref [] in
  List.iter(fun (p:Property.t)->
    check();
    let atoms=comparisons [] p.formula |> List.sort_uniq compare in
    let fireability=observations p in
    let key=fireability,atoms in
    let candidate=match Hashtbl.find_opt cache key with
      | Some candidate->candidate
      | None->
        let candidate=if cardinality && fireability=[] then cardinality_quotient atoms
          else best 3 net p None |> Option.map fst in
        Hashtbl.add cache key candidate;candidate in
    Option.iter(fun q->match map_properties ~check q [p] with
      | Some [mapped]->
        let key=q.place_image in
        (match Hashtbl.find_opt groups key with
         | Some (shared,ps)->
           (match map_properties ~check shared [p] with
            | Some [mapped]->Hashtbl.replace groups key (shared,mapped::ps)
            | _->())
         | None->order:=key::!order;Hashtbl.add groups key (q,[mapped]))
      | _->())candidate)properties;
  List.rev_map(fun key->let q,ps=Hashtbl.find groups key in q,List.rev ps)!order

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
